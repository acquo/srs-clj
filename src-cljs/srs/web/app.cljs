(ns srs.web.app
  "ClojureScript Reagent Web Console & Live Player (HTTP-FLV via mpegts.js + HLS via hls.js) for srs-clj."
  (:require [reagent.core :as r]
            [reagent.dom.client :as rdom]
            ["mpegts.js" :as mpegts]
            ["hls.js" :as Hls]))

(defonce state
  (r/atom {:config        nil
           :summary       nil
           :streams       []
           :clients       []
           :transcoders   []
           :selected      nil     ;; {:app "live" :name "hevc" :url "/live/hevc"}
           :protocol      :flv    ;; :flv or :hls
           :playing?      false
           :muted?        true
           :player-error  nil
           :auto-refresh? true
           :last-updated  nil}))

(defonce ^:private player-handle (atom nil))
(defonce ^:private video-el (atom nil))

(defn- format-bytes
  [n]
  (let [b (double (or n 0))]
    (cond
      (>= b (* 1024 1024 1024)) (str (.toFixed (/ b (* 1024 1024 1024)) 2) " GB")
      (>= b (* 1024 1024))      (str (.toFixed (/ b (* 1024 1024)) 2) " MB")
      (>= b 1024)               (str (.toFixed (/ b 1024) 1) " KB")
      :else                     (str (long b) " B"))))

(defn- format-duration
  [ms]
  (let [total-s (js/Math.floor (/ (or ms 0) 1000))
        h       (js/Math.floor (/ total-s 3600))
        m       (js/Math.floor (/ (mod total-s 3600) 60))
        s       (mod total-s 60)
        pad     #(if (< % 10) (str "0" %) (str %))]
    (str (pad h) ":" (pad m) ":" (pad s))))

(defn- media-base-url
  []
  (let [host     (.-hostname js/window.location)
        flv-port (get-in @state [:config :http_flv_port] 8080)]
    (str "http://" host ":" flv-port)))

(defn- stream-play-url
  [{:keys [app name]} protocol]
  (let [base (media-base-url)]
    (case protocol
      :flv (str base "/" app "/" name ".flv")
      :hls (str base "/" app "/" name ".m3u8")
      :rtc (str (.-origin js/window.location) "/rtc/v1/whep/?app=" app "&stream=" name))))

(defn destroy-player!
  []
  (when-let [{:keys [type instance]} @player-handle]
    (try
      (case type
        :flv (do
               (.pause instance)
               (.unload instance)
               (.detachMediaElement instance)
               (.destroy instance))
        :hls (.destroy instance)
        :rtc (.close instance)
        nil)
      (catch :default _ nil))
    (reset! player-handle nil))
  (when-let [v @video-el]
    (set! (.-srcObject v) nil)
    (set! (.-src v) ""))
  (swap! state assoc :playing? false))

(defn start-player!
  [stream protocol]
  (destroy-player!)
  (swap! state assoc
         :selected stream
         :protocol protocol
         :player-error nil)
  (when-let [v @video-el]
    (let [url (stream-play-url stream protocol)]
      (set! (.-muted v) (:muted? @state))
      (case protocol
        :flv
        (if (.isSupported mpegts)
          (let [p (.createPlayer mpegts
                                 #js {:type "flv"
                                      :isLive true
                                      :url url}
                                 #js {:enableWorker false
                                      :enableStashBuffer false
                                      :stashInitialSize 128})]
            (.attachMediaElement p v)
            (.on p (.. mpegts -Events -ERROR)
                 (fn [err-type err-detail]
                   (swap! state assoc :player-error
                          (str "HTTP-FLV error (" err-type "): " err-detail
                               " — Note: Chrome/Edge MSE may require H.264 or hardware HEVC support."))))
            (.load p)
            (-> (.play p)
                (.then #(swap! state assoc :playing? true))
                (.catch (fn [e]
                          (swap! state assoc :player-error (str "Autoplay blocked or playback error: " e)))))
            (reset! player-handle {:type :flv :instance p}))
          (swap! state assoc :player-error "mpegts.js MSE is not supported in this browser."))

        :hls
        (cond
          (.isSupported Hls)
          (let [h (Hls. #js {:lowLatencyMode true
                             :liveSyncDurationCount 2})]
            (.loadSource h url)
            (.attachMedia h v)
            (.on h (.. Hls -Events -MANIFEST_PARSED)
                 (fn []
                   (-> (.play v)
                       (.then #(swap! state assoc :playing? true))
                       (.catch (fn [e]
                                 (swap! state assoc :player-error (str "Playback error: " e)))))))
            (.on h (.. Hls -Events -ERROR)
                 (fn [_ data]
                   (when (.-fatal data)
                     (swap! state assoc :player-error
                            (str "HLS error: " (.-type data) " / " (.-details data))))))
            (reset! player-handle {:type :hls :instance h}))

          (.canPlayType v "application/vnd.apple.mpegurl")
          (do
            (set! (.-src v) url)
            (-> (.play v)
                (.then #(swap! state assoc :playing? true))
                (.catch (fn [e] (swap! state assoc :player-error (str e))))))

          :else
          (swap! state assoc :player-error "HLS is not supported in this browser."))

        :rtc
        (let [pc (js/RTCPeerConnection. #js {:iceServers #js []})]
          (.addTransceiver pc "video" #js {:direction "recvonly"})
          (set! (.-ontrack pc)
                (fn [ev]
                  (let [ms (or (aget (.-streams ev) 0) (js/MediaStream. #js [(.-track ev)]))]
                    (set! (.-srcObject v) ms)
                    (-> (.play v)
                        (.then #(swap! state assoc :playing? true))
                        (.catch (fn [e] (swap! state assoc :player-error (str "WebRTC play error: " e))))))))
          (reset! player-handle {:type :rtc :instance pc})
          (-> (.createOffer pc)
              (.then (fn [offer]
                       (.then (.setLocalDescription pc offer) (constantly offer))))
              (.then (fn [offer]
                       (js/fetch url #js {:method "POST"
                                          :headers #js {"Content-Type" "application/sdp"}
                                          :body (.-sdp offer)})))
              (.then (fn [resp]
                       (if (.-ok resp)
                         (.text resp)
                         (throw (js/Error. (str "WHEP HTTP " (.-status resp)))))))
              (.then (fn [answer-sdp]
                       (.setRemoteDescription pc #js {:type "answer" :sdp answer-sdp})))
              (.catch (fn [e]
                        (swap! state assoc :player-error (str "WebRTC WHEP error: " e))))))))))

(defn- fetch-json!
  [path on-ok]
  (-> (js/fetch path)
      (.then #(.json %))
      (.then #(on-ok (js->clj % :keywordize-keys true)))
      (.catch (fn [_] nil))))

(defn refresh-all!
  []
  (fetch-json! "/api/v1/summaries"
               #(swap! state assoc :summary (:data %) :last-updated (.toLocaleTimeString (js/Date.))))
  (fetch-json! "/api/v1/streams"
               #(swap! state assoc :streams (or (:streams %) [])))
  (fetch-json! "/api/v1/clients"
               #(swap! state assoc :clients (or (:clients %) [])))
  (fetch-json! "/api/v1/transcoders"
               #(swap! state assoc :transcoders (or (:jobs %) []))))

(defn start-transcode!
  [source-url profile]
  (-> (js/fetch "/api/v1/transcoders"
                #js {:method "POST"
                     :headers #js {"Content-Type" "application/json"}
                     :body (js/JSON.stringify #js {:source source-url :profile profile})})
      (.then #(.json %))
      (.then (fn [res]
               (let [m (js->clj res :keywordize-keys true)]
                 (when-not (= 0 (:code m))
                   (swap! state assoc :player-error (str "Transcode error: " (:error m)))))
               (refresh-all!)))
      (.catch #(swap! state assoc :player-error (str "Transcode request failed: " %)))))

(defn stop-transcode!
  [job-id]
  (-> (js/fetch (str "/api/v1/transcoders/" job-id) #js {:method "DELETE"})
      (.then #(refresh-all!))
      (.catch (fn [_] nil))))

(defn- codec-badge
  [codec]
  (case codec
    "hevc" [:span.badge.hevc "HEVC"]
    "avc"  [:span.badge.avc "H.264"]
    [:span.badge (or codec "unknown")]))

(defn- client-type-badge
  [t]
  (if (= t "fmle-publish")
    [:span.badge.pub "publish"]
    [:span.badge.play (or t "client")]))

(defn- header-view
  []
  (let [{:keys [summary auto-refresh? last-updated]} @state]
    [:header.header
     [:div.brand
      [:span.brand-dot]
      [:h1 "srs-clj"]
      [:span.tag (or (:version summary) "connecting...")]
      [:span.tag "ClojureScript + Reagent"]]
     [:div.header-actions
      [:a.btn
       {:href "/whip.html"
        :target "_blank"
        :style {:text-decoration "none" :background "rgba(34,197,94,0.18)" :color "#4ade80" :border-color "rgba(34,197,94,0.4)"}}
       "WHIP 瀏覽器推流"]
      (when last-updated
        [:span {:style {:font-size "0.75rem" :color "#9ca3af" :font-family "var(--mono)"}}
         (str "Updated " last-updated)])
      [:button.btn
       {:class (when auto-refresh? "active")
        :on-click #(swap! state update :auto-refresh? not)}
       (if auto-refresh? "Auto-Refresh: ON" "Auto-Refresh: OFF")]
      [:button.btn {:on-click refresh-all!} "Refresh"]]]))

(defn- stats-view
  []
  (let [{:keys [summary config]} @state]
    [:section.stats-grid
     [:div.stat-card
      [:div.stat-label "Uptime"]
      [:div.stat-value (format-duration (:uptime_ms summary))]
      [:div.stat-sub "Java 21 Virtual Threads"]]
     [:div.stat-card
      [:div.stat-label "Active Streams"]
      [:div.stat-value (or (:streams summary) 0)]
      [:div.stat-sub (str "RTMP :" (or (:rtmp_port config) "-"))]]
     [:div.stat-card
      [:div.stat-label "Connected Clients"]
      [:div.stat-value (or (:clients summary) 0)]
      [:div.stat-sub (str "HTTP-FLV / HLS :" (or (:http_flv_port config) "-"))]]
     [:div.stat-card
      [:div.stat-label "nREPL"]
      [:div.stat-value (if (:nrepl_port config) (str ":" (:nrepl_port config)) "OFF")]
      [:div.stat-sub "Live Clojure REPL"]]]))

(defn- player-view
  []
  (let [{:keys [selected protocol playing? muted? player-error]} @state]
    [:div.card
     [:div.card-header
      [:span.card-title
       (if selected
         (str "Live Player — " (:url selected))
         "Live Player")]
      [:div {:style {:display "flex" :gap "6px"}}
       [:button.btn.sm
        {:class (when (= protocol :flv) "active")
         :on-click #(if selected
                      (start-player! selected :flv)
                      (swap! state assoc :protocol :flv))}
        "HTTP-FLV"]
       [:button.btn.sm
        {:class (when (= protocol :hls) "active")
         :on-click #(if selected
                      (start-player! selected :hls)
                      (swap! state assoc :protocol :hls))}
        "HLS"]]]
     [:div.card-body
      [:div.video-wrap
       [:video
        {:ref #(reset! video-el %)
         :controls true
         :plays-inline true
         :muted muted?
         :style {:display (if selected "block" "none")}}]
       (when-not selected
         [:div.video-placeholder
          "Select an active stream on the right to start playing via HTTP-FLV or HLS."])]
      (when selected
        [:div
         [:div.player-controls
          [:div {:style {:display "flex" :gap "8px" :align-items "center"}}
           [:span.badge.live (if playing? "LIVE" "CONNECTING")]
           (codec-badge (:video_codec selected))]
          [:div {:style {:display "flex" :gap "8px"}}
           [:button.btn.sm
            {:on-click #(let [next-m (not muted?)]
                          (swap! state assoc :muted? next-m)
                          (when-let [v @video-el] (set! (.-muted v) next-m)))}
            (if muted? "Unmute" "Mute")]
           [:button.btn.sm.primary
            {:on-click #(start-player! selected protocol)}
            "Reload"]
           [:button.btn.sm.danger
            {:on-click #(do (destroy-player!) (swap! state assoc :selected nil :player-error nil))}
            "Stop"]]]
         [:div.url-bar (stream-play-url selected protocol)]])
      (when player-error
        [:div.error-banner player-error])]]))

(defn- streams-view
  []
  (let [{:keys [streams selected]} @state]
    [:div.card
     [:div.card-header
      [:span.card-title (str "Active Streams (" (count streams) ")")]
      [:span.badge.live "Real-time"]]
     [:div {:style {:overflow-x "auto"}}
      [:table
       [:thead
        [:tr
         [:th "Stream"]
         [:th "Codec"]
         [:th "Traffic"]
         [:th "Watch"]]]
       [:tbody
        (if (empty? streams)
          [:tr [:td.empty-row {:col-span 4} "No active streams. Push via RTMP to begin."]]
          (for [s streams]
            ^{:key (:id s)}
            [:tr {:style (when (= (:id s) (:id selected))
                           {:background "rgba(56, 189, 248, 0.08)"})}
             [:td.mono
              [:div (:url s)]
              [:div {:style {:font-size "0.7rem" :color "#9ca3af"}}
               (str "clients: " (:clients s) " · frames: " (:frames_in s))]]
             [:td (codec-badge (:video_codec s))]
             [:td.mono (format-bytes (:recv_bytes s))]
             [:td
              [:div {:style {:display "flex" :flex-wrap "wrap" :gap "5px"}}
               [:button.btn.sm.primary
                {:on-click #(start-player! s :flv)}
                "FLV"]
               [:button.btn.sm
                {:style {:background "rgba(34,197,94,0.18)" :color "#4ade80" :border-color "rgba(34,197,94,0.4)"}
                 :on-click #(start-player! s :rtc)}
                "WebRTC"]
               [:button.btn.sm
                {:on-click #(start-player! s :hls)}
                "HLS"]
               [:button.btn.sm
                {:title "Transcode to 480p H.264"
                 :on-click #(start-transcode! (:url s) "480p")}
                "→480p"]
               (when (= "hevc" (:video_codec s))
                 [:button.btn.sm
                  {:title "Transcode HEVC to browser-compatible H.264"
                   :on-click #(start-transcode! (:url s) "h264")}
                  "→H.264"])]]]))]]]]))

(defn- transcoders-view
  []
  (let [{:keys [transcoders]} @state]
    [:div.card {:style {:margin-bottom "18px"}}
     [:div.card-header
      [:span.card-title (str "Active Transcoders (" (count transcoders) ")")]
      [:span.tag "FFmpeg"]]
     [:div {:style {:overflow-x "auto"}}
      [:table
       [:thead
        [:tr
         [:th "ID"]
         [:th "Source → Target"]
         [:th "Profile"]
         [:th "Status"]
         [:th "Alive"]
         [:th "Action"]]]
       [:tbody
        (if (empty? transcoders)
          [:tr [:td.empty-row {:col-span 6} "No active transcoding jobs. Click →480p or →H.264 on any stream."]]
          (for [j transcoders]
            ^{:key (:id j)}
            [:tr
             [:td.mono (:id j)]
             [:td.mono (str (:source_key j) " → " (:target_key j))]
             [:td [:span.badge.avc (str (:profile j) " (" (:vcodec j) ")")]]
             [:td [:span.badge.live (:status j)]]
             [:td.mono (format-duration (:alive_ms j))]
             [:td
              [:button.btn.sm.danger
               {:on-click #(stop-transcode! (:id j))}
               "Stop"]]]))]]]]))

(defn- clients-view
  []
  (let [{:keys [clients]} @state]
    [:div.card
     [:div.card-header
      [:span.card-title (str "Connected Clients (" (count clients) ")")]]
     [:div {:style {:overflow-x "auto"}}
      [:table
       [:thead
        [:tr
         [:th "ID"]
         [:th "Role"]
         [:th "Endpoint"]
         [:th "Stream"]
         [:th "Alive"]
         [:th "Recv / Send"]]]
       [:tbody
        (if (empty? clients)
          [:tr [:td.empty-row {:col-span 6} "No connected clients."]]
          (for [c clients]
            ^{:key (:id c)}
            [:tr
             [:td.mono (:id c)]
             [:td (client-type-badge (:type c))]
             [:td.mono (str (:ip c) ":" (:port c))]
             [:td.mono (if (:stream c) (str "/" (:app c) "/" (:stream c)) "-")]
             [:td.mono (format-duration (:alive_ms c))]
             [:td.mono (str (format-bytes (:recv_bytes c)) " / " (format-bytes (:send_bytes c)))]]))]]]]))

(defn app-root
  []
  [:div.container
   [header-view]
   [stats-view]
   [:div.main-grid
    [player-view]
    [streams-view]]
   [transcoders-view]
   [clients-view]])

(defonce ^:private root (atom nil))

(defn ^:export init!
  []
  (fetch-json! "/api/v1/config" #(swap! state assoc :config (:data %)))
  (refresh-all!)
  (js/setInterval #(when (:auto-refresh? @state) (refresh-all!)) 1500)
  (let [el (.getElementById js/document "app")]
    (when-not @root
      (reset! root (rdom/create-root el)))
    (rdom/render @root [app-root])))
