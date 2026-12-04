(ns srs.abr.flv-ses-sim
  "Pure Clojure HTTP-FLV Live ABR Switching Simulator & Interactive HTML Report Generator.
   Models and compares the 3 mechanisms from ByteDance/TikTok Live (ACM SIGCOMM 2026):
     1. CES (Client-Executed Switching)           — Dual-stream overlap & bandwidth contention
     2. SES-Unbounded (Server-Executed, raw buf)  — Single stream, but stale high-br frames clog send buffer
     3. SES-Bounded (TikTok Live SIGCOMM '26)     — Algorithm 1 in-place SPS/PPS+IDR swap + Bounded Send Buffer"
  (:require [clojure.data.json :as json]))

(set! *warn-on-reflection* true)

;; 4-rung live HTTP-FLV ladder (kbps): 480p, 720p, 1080p-low, 1080p-high
(def flv-ladder [800 1500 2800 4500])

(def flv-scenarios
  [{:id          "weak-net"
    :name        "1. 弱網波動 (2~5 Mbps, 120ms RTT)"
    :short       "弱網波動 (Fig.6)"
    :desc        "對齊論文 Fig.6 弱網條件：頻寬在 1.4~4.8 Mbps 反覆波動，RTT=120ms，頻繁觸發降碼率與升碼率切換。"
    :rtt-ms      120.0
    :gop-offset  0.0
    :bw-fn       (fn [^double t]
                   (cond
                     (< t 18.0) 4600.0
                     (< t 38.0) 1400.0
                     (< t 58.0) 3600.0
                     (< t 78.0) 1100.0
                     (< t 98.0) 4800.0
                     :else      1700.0))}
   {:id          "urgent-drop"
    :name        "2. 頻寬驟降緊急降檔 (5M → 1.0M)"
    :short       "頻寬驟降保命"
    :desc        "4500 kbps 1080p 播放中遭遇斷崖跌至 1000 kbps，最能放大 CES 雙流搶頻寬與 Unbounded Send Buffer 堵車的差異。"
    :rtt-ms      100.0
    :gop-offset  0.0
    :bw-fn       (fn [^double t]
                   (cond
                     (< t 22.0) 5200.0
                     (< t 62.0) 1000.0
                     (< t 92.0) 3400.0
                     :else      1200.0))}
   {:id          "high-rtt"
    :name        "3. 高延遲跨區行動網 (180ms RTT)"
    :short       "高延遲 180ms"
    :desc        "高 RTT 導致切換請求抵達 Edge 時舊 GOP 已大部分在路上（論文 Fig.1b），考驗延遲到達下的平滑度與浪費流量。"
    :rtt-ms      180.0
    :gop-offset  0.15
    :bw-fn       (fn [^double t]
                   (cond
                     (< t 20.0) 4200.0
                     (< t 44.0) 1300.0
                     (< t 68.0) 3200.0
                     (< t 92.0) 1050.0
                     :else      4500.0))}
   {:id          "unaligned-gop"
    :name        "4. 非對齊 GOP 切換平滑度對決"
    :short       "非對齊 GOP"
    :desc        "模擬多 CDN / 獨立轉碼導致新舊檔位 IDR 偏移 300ms：CES 要嘛多拉重複流量、要嘛被迫跳幀 (PTS Gap > 100ms)。"
    :rtt-ms      90.0
    :gop-offset  0.30
    :bw-fn       (fn [^double t]
                   (cond
                     (< t 16.0) 4800.0
                     (< t 36.0) 1350.0
                     (< t 56.0) 4600.0
                     (< t 76.0) 1200.0
                     (< t 96.0) 3800.0
                     :else      1500.0))}])

(defn- target-rung-for-bw
  ^long [^double est-bw ^double buf-s]
  (let [safe (if (< buf-s 1.2) (* est-bw 0.72) (* est-bw 0.86))]
    (loop [i (dec (count flv-ladder))]
      (cond
        (<= i 0) 0
        (<= (double (nth flv-ladder i)) safe) i
        :else (recur (dec i))))))

(defn simulate-flv-mode
  "Simulate 120 seconds (60 × 2s GOPs) of HTTP-FLV live streaming under :ces, :ses-unbounded, or :ses-bounded."
  [mode {:keys [bw-fn rtt-ms gop-offset]}]
  (let [gop-s       2.0
        total-gops  60
        rtt-s       (/ (double rtt-ms) 1000.0)
        offset-s    (double gop-offset)
        ;; Bounded send buffer caps queued stale bytes to ~0.35s of current bitrate; unbounded can hold ~1.6s!
        buf-cap-s   (case mode
                      :ses-bounded   0.30
                      :ses-unbounded 1.55
                      :ces           0.80)]
    (loop [g           0
           t           0.0
           cur-idx     3          ;; start at 1080p (4500k)
           play-buf    2.2        ;; initial 2.2s playback buffer (negative start_pos)
           send-q-kb   0.0        ;; transport send buffer backlog (kbits)
           est-bw      4500.0
           series      (transient [])
           total-rebuf 0.0
           sw-rebuf    0.0
           sw-attempts 0
           sw-smooth   0
           wasted-kb   0.0
           sum-kbps    0.0]
      (if (>= g total-gops)
        (let [n       (double total-gops)
              vid-s   (* n gop-s)
              rebuf-r (* 100.0 (/ total-rebuf (+ vid-s total-rebuf)))]
          {:mode              (name mode)
           :avg_kbps          (Math/round (/ sum-kbps n))
           :rebuf_s           (/ (Math/round (* total-rebuf 100.0)) 100.0)
           :rebuf_ratio_pct   (/ (Math/round (* rebuf-r 100.0)) 100.0)
           :switches          sw-attempts
           :smooth_ratio_pct  (if (pos? sw-attempts)
                                (/ (Math/round (* 10000.0 (/ (double sw-smooth) (double sw-attempts)))) 100.0)
                                100.0)
           :rebuf_per_sw_ms   (if (pos? sw-attempts)
                                (Math/round (* 1000.0 (/ sw-rebuf (double sw-attempts))))
                                0)
           :wasted_kb         (Math/round (/ wasted-kb 8.0)) ;; convert kbits -> KB
           :series            (persistent! series)})
        (let [actual-bw (max 200.0 (double (bw-fn t)))
              ;; Server-side CCTK feedback gives SES fresher BW estimate; CES lags slightly via client observation
              alpha     (if (= mode :ces) 0.45 0.72)
              next-est  (+ (* alpha actual-bw) (* (- 1.0 alpha) est-bw))
              want-idx  (if (< g 2) cur-idx (target-rung-for-bw next-est play-buf))
              switching? (not= want-idx cur-idx)
              down?     (< want-idx cur-idx)
              old-br    (double (nth flv-ladder cur-idx))
              new-br    (double (nth flv-ladder want-idx))
              ;; Compute switching mechanics per mode
              ;; 1. Overlap / wasted data (only CES suffers dual-stream contention!)
              overlap-s (if (and switching? (= mode :ces))
                          (+ rtt-s (if down? 0.65 0.35) offset-s)
                          0.0)
              waste-now (* old-br overlap-s)
              ;; 2. Stale send-buffer drain penalty when switching down (SIGCOMM '26 §7.1):
              ;;    During congestion, an unbounded QUIC/TCP send buffer already holds ~1.2s of old high-br frames!
              stale-kb  (if (and switching? down?)
                          (let [cong-backlog (* old-br (if (< actual-bw old-br) 1.0 0.2))]
                            (case mode
                              :ses-bounded   (min (+ send-q-kb cong-backlog) (* old-br buf-cap-s))
                              :ses-unbounded (min (+ send-q-kb cong-backlog) (* old-br buf-cap-s))
                              :ces           (* old-br (+ (* 0.5 rtt-s) 0.35))))
                          0.0)
              ;; 3. Delivery time for this GOP (2s)
              gop-kb    (* new-br gop-s)
              ;; In CES, while old+new overlap, effective bandwidth for new stream is shared (contention!)
              eff-kb    (+ gop-kb waste-now stale-kb)
              ;; Add cache/origin fetch wait for SES (~0.5*RTT) or new-conn handshake for CES (~1.5*RTT)
              ctrl-oh   (if switching?
                          (if (= mode :ces) (* 1.5 rtt-s) (* 0.4 rtt-s))
                          0.0)
              dl-t      (+ ctrl-oh (/ eff-kb actual-bw))
              ;; 4. Buffer update & rebuffer calculation
              rebuf     (max 0.0 (- dl-t play-buf))
              next-buf  (min 4.0 (+ (max 0.0 (- play-buf dl-t)) gop-s))
              ;; Update simulated transport send-buffer backlog when actual-bw < new-br
              raw-q     (max 0.0 (+ (- send-q-kb stale-kb) (* (max 0.0 (- new-br actual-bw)) gop-s)))
              next-q    (min raw-q (* new-br buf-cap-s))
              ;; 5. Smoothness check (PTS gap < 100ms, per SIGCOMM '26 §6)
              ;; CES under congestion or unaligned GOP often suffers PTS gap > 100ms; SES aligns in-place!
              pts-gap-ms (if-not switching?
                           0.0
                           (case mode
                             :ces           (+ (* offset-s 1000.0)
                                               (if (and down? (> dl-t 2.1)) 140.0 20.0)
                                               (if (> rtt-ms 140.0) 60.0 0.0))
                             :ses-unbounded (+ (* offset-s 180.0) (if (> rebuf 0.4) 110.0 15.0))
                             :ses-bounded   (+ (* offset-s 120.0) (if (> rebuf 0.6) 80.0 10.0))))
              smooth?   (and switching? (< pts-gap-ms 100.0))
              pt        {:t      (/ (Math/round (* t 10.0)) 10.0)
                         :bw     (Math/round actual-bw)
                         :br     (long new-br)
                         :buf    (/ (Math/round (* next-buf 100.0)) 100.0)
                         :rebuf  (/ (Math/round (* rebuf 100.0)) 100.0)
                         :sw     (if switching? 1 0)}]
          (recur (inc g)
                 (+ t gop-s)
                 want-idx
                 next-buf
                 next-q
                 next-est
                 (conj! series pt)
                 (+ total-rebuf rebuf)
                 (+ sw-rebuf (if switching? rebuf 0.0))
                 (if switching? (inc sw-attempts) sw-attempts)
                 (if smooth? (inc sw-smooth) sw-smooth)
                 (+ wasted-kb waste-now)
                 (+ sum-kbps new-br)))))))

(defn run-all-flv-scenarios []
  {:generated_at (str (java.time.Instant/now))
   :ladder       flv-ladder
   :scenarios
   (mapv (fn [sc]
           {:id      (:id sc)
            :name    (:name sc)
            :short   (:short sc)
            :desc    (:desc sc)
            :rtt_ms  (:rtt-ms sc)
            :results {:ces           (simulate-flv-mode :ces sc)
                      :ses_unbounded (simulate-flv-mode :ses-unbounded sc)
                      :ses_bounded   (simulate-flv-mode :ses-bounded sc)}})
         flv-scenarios)})

(defn render-html-report
  ^String [data]
  (let [json-data (json/write-str data)]
    (str "<!DOCTYPE html>
<html lang=\"zh-Hant\">
<head>
  <meta charset=\"UTF-8\" />
  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\" />
  <title>HTTP-FLV 拉流 ABR 深度解析與實測報告：抖音 SES vs 騰訊 CES vs 快手 LAS</title>
  <style>
    :root { --bg:#0b0e14; --card:#141923; --border:#1e293b; --text:#e2e8f0; --muted:#94a3b8;
            --ces:#f43f5e; --sesu:#f59e0b; --sesb:#22c55e; --accent:#38bdf8; --bw:#64748b; }
    * { box-sizing:border-box; margin:0; padding:0; }
    body { background:var(--bg); color:var(--text); font-family:system-ui,-apple-system,Segoe UI,Roboto,sans-serif; padding:24px; line-height:1.6; }
    .container { max-width:1220px; margin:0 auto; }
    header { display:flex; justify-content:space-between; align-items:flex-end; flex-wrap:wrap; gap:12px; margin-bottom:22px; border-bottom:1px solid var(--border); padding-bottom:16px; }
    h1 { font-size:24px; color:#f8fafc; }
    .sub { color:var(--muted); font-size:13px; margin-top:4px; }
    a.back { color:var(--accent); text-decoration:none; font-size:13px; border:1px solid var(--border); padding:6px 12px; border-radius:8px; }
    .panel { background:var(--card); border:1px solid var(--border); border-radius:12px; padding:18px 20px; margin-bottom:18px; }
    .panel h2 { font-size:17px; margin-bottom:10px; color:#f8fafc; }
    .grid-3 { display:grid; grid-template-columns:repeat(auto-fit,minmax(290px,1fr)); gap:14px; margin-bottom:18px; }
    .card { background:#0f141d; border:1px solid var(--border); border-left:4px solid var(--accent); border-radius:10px; padding:14px 16px; }
    .card h3 { font-size:15px; margin-bottom:6px; }
    .card p { font-size:12.5px; color:var(--muted); }
    .c-red { color:var(--ces); } .c-amber { color:var(--sesu); } .c-green { color:var(--sesb); } .c-blue { color:var(--accent); }
    pre.diagram { background:#090d14; border:1px solid var(--border); border-radius:8px; padding:14px; font-family:ui-monospace,Consolas,monospace; font-size:12px; overflow-x:auto; color:#cbd5e1; line-height:1.5; }
    table { width:100%; border-collapse:collapse; font-size:13px; margin-top:8px; }
    th, td { padding:9px 11px; border-bottom:1px solid var(--border); text-align:right; }
    th:first-child, td:first-child { text-align:left; }
    th { color:var(--muted); font-weight:600; font-size:12px; }
    .best { color:#22c55e; font-weight:700; }
    .bad { color:#f43f5e; font-weight:700; }
    .tabs { display:flex; gap:8px; flex-wrap:wrap; margin-bottom:14px; }
    .tab { background:var(--card); color:var(--muted); border:1px solid var(--border); border-radius:8px; padding:8px 14px; cursor:pointer; font-size:13px; font-weight:600; }
    .tab.active { background:#0284c7; color:#fff; border-color:#0284c7; }
    .legend { display:flex; gap:16px; flex-wrap:wrap; font-size:12px; color:var(--muted); margin:8px 0; }
    .leg { display:flex; align-items:center; gap:6px; }
    .dot { width:10px; height:10px; border-radius:50%; display:inline-block; }
    canvas { width:100%; height:250px; display:block; background:#0f141d; border-radius:8px; border:1px solid var(--border); }
    .charts-2 { display:grid; grid-template-columns:1fr 1fr; gap:16px; }
    @media (max-width:860px) { .charts-2 { grid-template-columns:1fr; } }
    .paper-box { display:grid; grid-template-columns:repeat(auto-fit,minmax(200px,1fr)); gap:12px; margin-top:10px; }
    .kpi { background:#0f141d; border:1px solid var(--border); border-radius:10px; padding:12px 14px; }
    .kpi .v { font-size:22px; font-weight:800; color:var(--sesb); }
    .kpi .l { font-size:12px; color:var(--muted); margin-top:2px; }
    footer { text-align:center; color:var(--muted); font-size:12px; margin-top:22px; }
  </style>
</head>
<body>
<div class=\"container\">
  <header>
    <div>
      <h1>⚡ HTTP-FLV 拉流 ABR 架構與實測報告：SES vs CES</h1>
      <div class=\"sub\">基於 ByteDance / TikTok Live (ACM SIGCOMM ’26) 論文實戰解析 · 橫向對比 抖音 SES / 騰訊雲 CSS / 快手 LAS / DASH-HLS</div>
    </div>
    <a class=\"back\" href=\"./index.html\">← 返回報告總覽</a>
  </header>

  <div class=\"panel\">
    <h2>1. 為什麼 HTTP-FLV 做拉流 ABR 這麼難？（CES vs SES 本質差異）</h2>
    <pre class=\"diagram\">【傳統 CES（Client-Executed Switching — 雙流並行搶頻寬）】
  連線 1 (1080p): [GOP 1][GOP 2][GOP 3 還在路上搶頻寬... ] ──X (Client 收到新 IDR 才敢斷)
  連線 2  (480p):                └──► [新請求 + 握手 + 480p GOP 3]  ← 弱網下兩條流互搶，容易卡死或跳幀！

【抖音 SES（Server-Executed Switching — 單條流原地無縫換源，SIGCOMM '26）】
  唯一連線 (QUIC): [1080p GOP 1][1080p GOP 2]──★ Server 在下個 Key Frame 原地換源 ★──[480p Script+SPS/PPS][480p GOP 3]
  控制請求 (極小):                       ▲ GET target=480p&amp;session_token=T1 (不回傳視訊，0 頻寬爭搶！)</pre>
    <div class=\"paper-box\">
      <div class=\"kpi\"><div class=\"v\">-28.7%</div><div class=\"l\">SIGCOMM ’26 弱網卡頓率降幅 (SES vs CES)</div></div>
      <div class=\"kpi\"><div class=\"v\">+35.5%</div><div class=\"l\">降碼率平滑切換率提升 (PTS Gap &lt; 100ms)</div></div>
      <div class=\"kpi\"><div class=\"v\">-13.3%</div><div class=\"l\">單次降碼率切換卡頓時長降幅</div></div>
      <div class=\"kpi\"><div class=\"v\">0 KB</div><div class=\"l\">SES 切換期間新舊流重疊浪費流量</div></div>
    </div>
  </div>

  <div class=\"panel\">
    <h2>2. 業界四大流派橫向對比（抖音 / 騰訊 / 快手 / DASH-HLS）</h2>
    <table>
      <thead>
        <tr>
          <th>架構流派</th>
          <th>切換執行者</th>
          <th>切換時連線數</th>
          <th>關鍵幀對齊機制</th>
          <th>核心優缺點</th>
        </tr>
      </thead>
      <tbody>
        <tr>
          <td class=\"c-green\"><b>抖音 / TikTok Live (SES)</b></td>
          <td>Edge Server</td>
          <td class=\"best\">1 條（原地換源）</td>
          <td>Algorithm 1 動態對齊 + 嚴禁 PTS 倒播 + 原地注入 SPS/PPS</td>
          <td>0 雙流搶頻寬、弱網最強、配 CCTK + Bounded Send Buffer；需 Edge 維護 Session Token</td>
        </tr>
        <tr>
          <td class=\"c-blue\"><b>騰訊雲標準直播 (CSS)</b></td>
          <td>Client (CES)</td>
          <td>2 條並行預拉</td>
          <td>雲端轉碼模板強制 GOP + PTS 嚴格對齊 (`switchStream`)</td>
          <td>CDN 無狀態好部署、好網平滑；弱網降檔雙流搶頻寬（低延遲主力另走 WebRTC 快直播 LEB）</td>
        </tr>
        <tr>
          <td class=\"c-amber\"><b>快手 LAS 標準</b></td>
          <td>Client (CES)</td>
          <td>2 條並行 / 切流</td>
          <td>LAS Manifest + <b>H.264/265 SEI 植入牆鐘/GOP 錨點</b></td>
          <td>SEI 跟著碼流穿過任何第三方 CDN，對齊精準；本質仍屬 Client 端執行切換</td>
        </tr>
        <tr>
          <td><b>HLS / MPEG-DASH</b></td>
          <td>Client (CES)</td>
          <td>1 條（分片自動停）</td>
          <td>固定 2–6s 切片天生對齊，舊片傳完自動結束</td>
          <td>最簡單、無搶頻寬（除非 Prefetch/棄片）；但切換粒度粗、直播延遲高</td>
        </tr>
      </tbody>
    </table>
  </div>

  <div class=\"grid-3\">
    <div class=\"card\" style=\"border-left-color:var(--ces)\">
      <h3 class=\"c-red\">模擬組 A：CES（傳統雙流切換）</h3>
      <p>Client 另開新連線拉目標檔位，舊流持續傳輸直到新流 IDR 抵達。弱網下雙流搶佔頻寬，且非對齊 GOP / 高 RTT 下容易觸發 PTS Gap &gt; 100ms 跳幀。</p>
    </div>
    <div class=\"card\" style=\"border-left-color:var(--sesu)\">
      <h3 class=\"c-amber\">模擬組 B：SES (未控管 Send Buffer)</h3>
      <p>復現論文 §7.1 踩坑：雖已改為單流原地換源，但底層 QUIC/TCP Send Buffer 塞滿舊流高碼率幀，導致降碼率的新流被堵在後面。</p>
    </div>
    <div class=\"card\" style=\"border-left-color:var(--sesb)\">
      <h3 class=\"c-green\">模擬組 C：SES + Bounded Send Buffer</h3>
      <p>抖音 SIGCOMM ’26 完整版：單流原地注入 SPS/PPS + IDR + 每 GOP 控管發送緩衝深度 + Server 端 CCTK 頻寬回饋，零重疊浪費、最低卡頓。</p>
    </div>
  </div>

  <div class=\"panel\">
    <h2>3. 全場景實測總表（4 檔 HTTP-FLV [800 / 1500 / 2800 / 4500 kbps] · 120s）</h2>
    <table id=\"summaryTable\"></table>
  </div>

  <div class=\"tabs\" id=\"tabs\"></div>

  <div class=\"panel\">
    <h2 id=\"scTitle\"></h2>
    <div class=\"sub\" id=\"scDesc\" style=\"margin-bottom:12px\"></div>
    <table id=\"scTable\"></table>
  </div>

  <div class=\"panel\">
    <h2>📈 碼率切換軌跡 vs 真實下行頻寬 (kbps)</h2>
    <div class=\"legend\">
      <span class=\"leg\"><span class=\"dot\" style=\"background:var(--bw)\"></span>真實下行頻寬</span>
      <span class=\"leg\"><span class=\"dot\" style=\"background:var(--ces)\"></span>CES (雙流搶頻寬)</span>
      <span class=\"leg\"><span class=\"dot\" style=\"background:var(--sesu)\"></span>SES (無緩衝上限)</span>
      <span class=\"leg\"><span class=\"dot\" style=\"background:var(--sesb)\"></span>SES + Bounded Buffer (完整版)</span>
    </div>
    <canvas id=\"cBitrate\" height=\"250\"></canvas>
  </div>

  <div class=\"charts-2\">
    <div class=\"panel\">
      <h2>🔋 播放器緩衝水位 Buffer (秒)</h2>
      <canvas id=\"cBuffer\" height=\"230\"></canvas>
    </div>
    <div class=\"panel\">
      <h2>⏱️ 單 GOP 卡頓時長分佈 Rebuffer (秒)</h2>
      <canvas id=\"cRebuf\" height=\"230\"></canvas>
    </div>
  </div>

  <footer>Generated by srs-clj (Pure Clojure HTTP-FLV SES vs CES Simulator) · <span id=\"genAt\"></span></footer>
</div>

<script>
const DATA = " json-data ";
const MODES = [
  { key:'ces',           label:'CES (客戶端雙流)',      color:'#f43f5e', cls:'c-red' },
  { key:'ses_unbounded', label:'SES (無 SendBuf 控管)', color:'#f59e0b', cls:'c-amber' },
  { key:'ses_bounded',   label:'SES + Bounded Buffer',  color:'#22c55e', cls:'c-green' }
];
document.getElementById('genAt').textContent = DATA.generated_at;

function renderSummary() {
  let html = '<thead><tr><th>弱網場景</th><th class=\"c-red\">CES (卡頓率 / 平滑率 / 浪費)</th><th class=\"c-amber\">SES 無控管 (卡頓率 / 平滑率)</th><th class=\"c-green\">SES 完整版 (卡頓率 / 平滑率 / 浪費)</th></tr></thead><tbody>';
  DATA.scenarios.forEach(sc => {
    const minR = Math.min(...MODES.map(m => sc.results[m.key].rebuf_ratio_pct));
    html += `<tr><td><b>${sc.name}</b></td>`;
    MODES.forEach(m => {
      const r = sc.results[m.key];
      const cls = r.rebuf_ratio_pct === minR ? 'best' : (m.key === 'ces' ? 'bad' : '');
      const waste = m.key === 'ses_unbounded' ? '' : ` / ${r.wasted_kb} KB`;
      html += `<td class=\"${cls}\">${r.rebuf_ratio_pct.toFixed(2)}% <span style=\"color:#94a3b8;font-weight:400\">(${r.smooth_ratio_pct.toFixed(0)}%${waste})</span></td>`;
    });
    html += '</tr>';
  });
  html += '</tbody>';
  document.getElementById('summaryTable').innerHTML = html;
}

function drawChart(id, seriesList, unit, maxYIn) {
  const cv = document.getElementById(id);
  const dpr = window.devicePixelRatio || 1;
  const W = cv.clientWidth || 560, H = cv.height;
  cv.width = W * dpr; cv.height = H * dpr;
  const ctx = cv.getContext('2d'); ctx.scale(dpr, dpr);
  ctx.clearRect(0, 0, W, H);
  const pad = { l:48, r:14, t:14, b:26 };
  const pw = W - pad.l - pad.r, ph = H - pad.t - pad.b;
  let maxY = maxYIn || 1;
  seriesList.forEach(s => s.pts.forEach(p => { if (p.y > maxY) maxY = p.y; }));
  const maxX = 120;
  ctx.strokeStyle = '#1e293b'; ctx.lineWidth = 1; ctx.fillStyle = '#64748b'; ctx.font = '11px ui-monospace,monospace';
  for (let i = 0; i <= 4; i++) {
    const yv = maxY * i / 4, py = pad.t + ph - ph * i / 4;
    ctx.beginPath(); ctx.moveTo(pad.l, py); ctx.lineTo(W - pad.r, py); ctx.stroke();
    ctx.fillText((maxY < 10 ? yv.toFixed(1) : Math.round(yv)) + unit, 4, py + 4);
  }
  for (let i = 0; i <= 6; i++) {
    const xv = Math.round(maxX * i / 6), px = pad.l + pw * i / 6;
    ctx.fillText(xv + 's', px - 10, H - 7);
  }
  seriesList.forEach(s => {
    ctx.beginPath(); ctx.strokeStyle = s.color; ctx.lineWidth = s.width || 2;
    if (s.dash) ctx.setLineDash(s.dash); else ctx.setLineDash([]);
    s.pts.forEach((p, i) => {
      const px = pad.l + (p.x / maxX) * pw;
      const py = pad.t + ph - (p.y / maxY) * ph;
      if (i === 0) ctx.moveTo(px, py); else ctx.lineTo(px, py);
    });
    ctx.stroke();
  });
  ctx.setLineDash([]);
}

let activeIdx = 0;
function renderScenario(idx) {
  activeIdx = idx;
  const sc = DATA.scenarios[idx];
  document.querySelectorAll('.tab').forEach((t, i) => t.classList.toggle('active', i === idx));
  document.getElementById('scTitle').textContent = sc.name;
  document.getElementById('scDesc').textContent = sc.desc;

  const minR = Math.min(...MODES.map(m => sc.results[m.key].rebuf_ratio_pct));
  let html = '<thead><tr><th>切換機制</th><th>平均碼率</th><th>總卡頓時長</th><th>卡頓率</th><th>單次切換平均卡頓</th><th>平滑切換率 (&lt;100ms)</th><th>雙流重疊浪費</th></tr></thead><tbody>';
  MODES.forEach(m => {
    const r = sc.results[m.key];
    html += `<tr>
      <td class=\"${m.cls}\"><b>${m.label}</b></td>
      <td>${r.avg_kbps} kbps</td>
      <td class=\"${r.rebuf_ratio_pct === minR ? 'best' : 'bad'}\">${r.rebuf_s.toFixed(2)} s</td>
      <td class=\"${r.rebuf_ratio_pct === minR ? 'best' : 'bad'}\">${r.rebuf_ratio_pct.toFixed(2)}%</td>
      <td>${r.rebuf_per_sw_ms} ms</td>
      <td class=\"${r.smooth_ratio_pct >= 90 ? 'best' : 'bad'}\">${r.smooth_ratio_pct.toFixed(1)}%</td>
      <td class=\"${r.wasted_kb === 0 ? 'best' : 'bad'}\">${r.wasted_kb} KB</td>
    </tr>`;
  });
  html += '</tbody>';
  document.getElementById('scTable').innerHTML = html;

  const bwPts = sc.results.ses_bounded.series.map(p => ({ x:p.t, y:p.bw }));
  drawChart('cBitrate', [
    { color:'#64748b', width:1.6, dash:[5,4], pts: bwPts },
    ...MODES.map(m => ({ color:m.color, width:2.2, pts: sc.results[m.key].series.map(p => ({ x:p.t, y:p.br })) }))
  ], 'k', 5500);

  drawChart('cBuffer', MODES.map(m => ({
    color:m.color, width:2.2, pts: sc.results[m.key].series.map(p => ({ x:p.t, y:p.buf }))
  })), 's', 4.5);

  drawChart('cRebuf', MODES.map(m => ({
    color:m.color, width:2.2, pts: sc.results[m.key].series.map(p => ({ x:p.t, y:p.rebuf }))
  })), 's', 1.5);
}

const tabsEl = document.getElementById('tabs');
DATA.scenarios.forEach((sc, i) => {
  const b = document.createElement('button');
  b.className = 'tab'; b.textContent = sc.short;
  b.onclick = () => renderScenario(i);
  tabsEl.appendChild(b);
});
renderSummary();
renderScenario(0);
window.addEventListener('resize', () => renderScenario(activeIdx));
</script>
</body>
</html>")))

(defn generate-report!
  ([] (generate-report! "docs/http-flv-ses-vs-ces-report.html"))
  ([^String out-path]
   (let [data (run-all-flv-scenarios)
         html (render-html-report data)]
     (spit out-path html)
     (println (format "[FLV SES/CES Report] Generated %s (%d bytes)" out-path (count html)))
     data)))
