(ns srs.abr.sim
  "HLS / DASH Downlink Segment Playback Simulator & Interactive HTML Report Generator.
   Runs Throughput-EWMA, BOLA, and FastMPC across 5 realistic downlink network scenarios
   and produces docs/abr-hls-dash-report.html."
  (:require [clojure.data.json :as json]
            [srs.abr.algorithms :as abr]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; 5 Realistic Downlink Network Scenarios (180 seconds, bw in kbps as fn of t-sec)
;; ---------------------------------------------------------------------------

(def scenarios
  [{:id       "jitter"
    :name     "1. 穩中帶偶發抖動"
    :short    "偶發抖動"
    :desc     "頻寬多數維持 4500 kbps，偶爾出現 4 次短暫 4 秒劇降 (600 kbps)，考驗演算法是否被短暫抖動誤導而大幅降畫質。"
    :bw-fn    (fn [^double t]
                (if (or (and (>= t 28.0) (< t 32.0))
                        (and (>= t 68.0) (< t 72.0))
                        (and (>= t 110.0) (< t 114.0))
                        (and (>= t 148.0) (< t 152.0)))
                  600.0
                  4500.0))}
   {:id       "cliff"
    :name     "2. 地鐵斷崖驟降與恢復"
    :short    "地鐵斷崖"
    :desc     "6000 kbps 高速進隧道瞬間斷崖至 500 kbps 維持 40 秒，出隧道後迅速恢復 6000 kbps，考驗保命零卡頓與恢復速度。"
    :bw-fn    (fn [^double t]
                (cond
                  (< t 40.0)  6000.0
                  (< t 80.0)  500.0
                  :else       6000.0))}
   {:id       "mobile4g"
    :name     "3. 4G 移動劇烈震盪"
    :short    "4G 劇烈震盪"
    :desc     "行車移動網路：每 12 秒在 700 kbps 與 5200 kbps 之間劇烈切換，考驗平滑度與抗震盪能力。"
    :bw-fn    (fn [^double t]
                (if (even? (long (quot t 12.0))) 5200.0 700.0))}
   {:id       "ramp"
    :name     "4. 階梯惡化與緩步恢復"
    :short    "階梯降速恢復"
    :desc     "頻寬依序由 6000 → 2400 → 900 kbps 惡化，接著緩步階梯爬回 2200 → 4000 → 6000 kbps。"
    :bw-fn    (fn [^double t]
                (cond
                  (< t 30.0)  6000.0
                  (< t 60.0)  2400.0
                  (< t 95.0)  900.0
                  (< t 125.0) 2200.0
                  (< t 150.0) 4000.0
                  :else       6000.0))}
   {:id       "constrained"
    :name     "5. 長期中低頻寬受限 (1.8 Mbps)"
    :short    "中低頻寬受限"
    :desc     "可用頻寬長期在 1500 ~ 2100 kbps 之間小幅起伏（剛好卡在 480p 1500k 與 720p 3000k 之間），最容易誘發反覆撞牆切換。"
    :bw-fn    (fn [^double t]
                (+ 1800.0 (* 300.0 (Math/sin (* t 0.18)))))}])

(defn- download-segment-time
  "Integrate time-varying bandwidth `bw-fn(t)` starting at `t0` to download `size-kbits` (plus `rtt-s`)."
  ^double [bw-fn ^double t0 ^double size-kbits ^double rtt-s]
  (let [dt 0.05]
    (loop [t (+ t0 rtt-s) rem-kb size-kbits]
      (if (<= rem-kb 0.0)
        (- t t0)
        (let [bw    (max 50.0 (double (bw-fn t)))
              chunk (* bw dt)]
          (if (>= chunk rem-kb)
            (- (+ t (/ rem-kb bw)) t0)
            (recur (+ t dt) (- rem-kb chunk))))))))

(defn simulate-abr
  "Simulate 90 × 2s HLS/DASH segments (180s video) for `algo` (:throughput, :bola, :mpc) under `scenario`."
  [algo {:keys [bw-fn]} & {:keys [ladder seg-count seg-dur-s max-buffer-s rtt-s]
                           :or   {ladder       abr/default-ladder
                                  seg-count    90
                                  seg-dur-s    2.0
                                  max-buffer-s 30.0
                                  rtt-s        0.04}}]
  (let [seg-d (double seg-dur-s)
        max-b (double max-buffer-s)
        rtt   (double rtt-s)]
    (loop [seg-i      0
           wall-t     0.0
           buf        0.0
           last-idx   0
           tput-hist  []
           series     (transient [])
           sum-kbps   0.0
           sum-buf    0.0
           min-buf    max-b
           total-rebuf 0.0
           switches   0
           sum-sw-mag 0.0
           total-qoe  0.0]
      (if (>= seg-i (long seg-count))
        (let [n (double seg-count)]
          {:algo            (name algo)
           :avg_kbps        (Math/round (/ sum-kbps n))
           :rebuf_s         (/ (Math/round (* total-rebuf 100.0)) 100.0)
           :rebuf_ratio_pct (/ (Math/round (* (/ total-rebuf (+ (* n seg-d) total-rebuf)) 10000.0)) 100.0)
           :switches        switches
           :avg_switch_kbps (if (pos? switches) (Math/round (/ sum-sw-mag (double switches))) 0)
           :avg_buf_s       (/ (Math/round (* (/ sum-buf n) 10.0)) 10.0)
           :min_buf_s       (/ (Math/round (* min-buf 10.0)) 10.0)
           :qoe             (/ (Math/round (* total-qoe 10.0)) 10.0)
           :series          (persistent! series)})
        (let [idx      (if (zero? seg-i)
                         0 ;; cold start at lowest rung for fast startup
                         (abr/select-rung algo {:ladder       ladder
                                                :tput-history tput-hist
                                                :buffer-s     buf
                                                :last-idx     last-idx
                                                :seg-dur-s    seg-d
                                                :max-buffer-s max-b
                                                :rtt-s        rtt}))
              br       (double (nth ladder idx))
              prev-br  (double (nth ladder last-idx))
              size-kb  (* br seg-d)
              dl-t     (download-segment-time bw-fn wall-t size-kb rtt)
              meas-bw  (/ size-kb (max 0.01 (- dl-t rtt)))
              ;; Startup (seg 0) fills initial buffer without counting as mid-stream rebuffer
              rebuf    (if (zero? seg-i) 0.0 (max 0.0 (- dl-t buf)))
              buf-post (+ (max 0.0 (- buf dl-t)) seg-d)
              ;; If buffer exceeds max-buffer, player sleeps until space is available
              sleep-t  (max 0.0 (- buf-post max-b))
              next-buf (- buf-post sleep-t)
              next-t   (+ wall-t dl-t sleep-t)
              sw?      (and (pos? seg-i) (not= idx last-idx))
              sw-mag   (if sw? (Math/abs (- br prev-br)) 0.0)
              step-qoe (- (/ br 1000.0)
                          (* abr/qoe-rebuf-penalty rebuf)
                          (* abr/qoe-smooth-penalty (/ sw-mag 1000.0)))
              cur-bw   (double (bw-fn wall-t))
              pt       {:seg   seg-i
                        :t     (/ (Math/round (* wall-t 10.0)) 10.0)
                        :bw    (Math/round cur-bw)
                        :br    (long br)
                        :buf   (/ (Math/round (* next-buf 10.0)) 10.0)
                        :rebuf (/ (Math/round (* rebuf 100.0)) 100.0)
                        :qoe   (/ (Math/round (* (+ total-qoe step-qoe) 10.0)) 10.0)}]
          (recur (inc seg-i)
                 next-t
                 next-buf
                 idx
                 (conj (if (>= (count tput-hist) 20) (subvec tput-hist 1) tput-hist) meas-bw)
                 (conj! series pt)
                 (+ sum-kbps br)
                 (+ sum-buf next-buf)
                 (if (zero? seg-i) next-buf (min min-buf next-buf))
                 (+ total-rebuf rebuf)
                 (if sw? (inc switches) switches)
                 (+ sum-sw-mag sw-mag)
                 (+ total-qoe step-qoe)))))))

(defn run-all-scenarios
  "Run Throughput-EWMA, BOLA, and FastMPC across all 5 downlink scenarios."
  []
  {:generated_at (str (java.time.Instant/now))
   :ladder       abr/default-ladder
   :seg_dur_s    2.0
   :seg_count    90
   :scenarios
   (mapv (fn [sc]
           {:id      (:id sc)
            :name    (:name sc)
            :short   (:short sc)
            :desc    (:desc sc)
            :results {:throughput (simulate-abr :throughput sc)
                      :bola       (simulate-abr :bola sc)
                      :mpc        (simulate-abr :mpc sc)}})
         scenarios)})

(defn render-html-report
  "Render a self-contained interactive HTML report comparing Throughput-EWMA, BOLA, and FastMPC."
  ^String [data]
  (let [json-data (json/write-str data)]
    (str "<!DOCTYPE html>
<html lang=\"zh-Hant\">
<head>
  <meta charset=\"UTF-8\" />
  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\" />
  <title>HLS / DASH 拉流 ABR 演算法實驗報告 (Throughput vs BOLA vs FastMPC)</title>
  <style>
    :root { --bg:#0b0e14; --card:#141923; --border:#1e293b; --text:#e2e8f0; --muted:#94a3b8;
            --tput:#38bdf8; --bola:#f59e0b; --mpc:#22c55e; --bw:#64748b; --red:#f43f5e; }
    * { box-sizing:border-box; margin:0; padding:0; }
    body { background:var(--bg); color:var(--text); font-family:system-ui,-apple-system,Segoe UI,Roboto,sans-serif; padding:24px; line-height:1.5; }
    .container { max-width:1200px; margin:0 auto; }
    header { display:flex; justify-content:space-between; align-items:flex-end; flex-wrap:wrap; gap:12px; margin-bottom:22px; border-bottom:1px solid var(--border); padding-bottom:16px; }
    h1 { font-size:24px; color:#f8fafc; }
    .sub { color:var(--muted); font-size:13px; margin-top:4px; }
    a.back { color:var(--tput); text-decoration:none; font-size:13px; border:1px solid var(--border); padding:6px 12px; border-radius:8px; }
    .algo-grid { display:grid; grid-template-columns:repeat(auto-fit,minmax(280px,1fr)); gap:14px; margin-bottom:22px; }
    .algo-card { background:var(--card); border:1px solid var(--border); border-left:4px solid var(--tput); border-radius:10px; padding:14px 16px; }
    .algo-card h3 { font-size:15px; margin-bottom:6px; }
    .algo-card p { font-size:12.5px; color:var(--muted); }
    .c-blue { color:var(--tput); } .c-amber { color:var(--bola); } .c-green { color:var(--mpc); }
    .tabs { display:flex; gap:8px; flex-wrap:wrap; margin-bottom:16px; }
    .tab { background:var(--card); color:var(--muted); border:1px solid var(--border); border-radius:8px; padding:8px 14px; cursor:pointer; font-size:13px; font-weight:600; }
    .tab.active { background:#0284c7; color:#fff; border-color:#0284c7; }
    .panel { background:var(--card); border:1px solid var(--border); border-radius:12px; padding:18px; margin-bottom:18px; }
    .panel h2 { font-size:17px; margin-bottom:6px; }
    .sc-desc { font-size:13px; color:var(--muted); margin-bottom:14px; }
    table { width:100%; border-collapse:collapse; font-size:13px; margin-top:8px; }
    th, td { padding:10px 12px; border-bottom:1px solid var(--border); text-align:right; }
    th:first-child, td:first-child { text-align:left; }
    th { color:var(--muted); font-weight:600; font-size:12px; }
    .best { color:#22c55e; font-weight:700; }
    .bad { color:#f43f5e; font-weight:700; }
    .legend { display:flex; gap:16px; flex-wrap:wrap; font-size:12px; color:var(--muted); margin:10px 0 8px; }
    .leg { display:flex; align-items:center; gap:6px; }
    .dot { width:10px; height:10px; border-radius:50%; display:inline-block; }
    canvas { width:100%; height:260px; display:block; background:#0f141d; border-radius:8px; border:1px solid var(--border); }
    .charts-2 { display:grid; grid-template-columns:1fr 1fr; gap:16px; }
    @media (max-width:860px) { .charts-2 { grid-template-columns:1fr; } }
    footer { text-align:center; color:var(--muted); font-size:12px; margin-top:24px; }
  </style>
</head>
<body>
<div class=\"container\">
  <header>
    <div>
      <h1>📺 HLS / DASH 拉流端 ABR 演算法對比實驗報告</h1>
      <div class=\"sub\">5 檔位碼率階梯 [400 / 800 / 1500 / 3000 / 5500 kbps] · 2s 分片 × 90 片 (180s) · SIGCOMM 線性 QoE 評分</div>
    </div>
    <a class=\"back\" href=\"./index.html\">← 返回報告總覽</a>
  </header>

  <div class=\"algo-grid\">
    <div class=\"algo-card\" style=\"border-left-color:var(--tput)\">
      <h3 class=\"c-blue\">1. Throughput-EWMA（吞吐量法）</h3>
      <p>以過去分片下載速率的指數移動平均 (α=0.35) × 0.85 安全係數直接選檔。反應最快，但遇到網路抖動容易頻繁上下切換。</p>
    </div>
    <div class=\"algo-card\" style=\"border-left-color:var(--bola)\">
      <h3 class=\"c-amber\">2. BOLA（純 Buffer 水位法 · dash.js 預設）</h3>
      <p>完全不預測頻寬！透過 Lyapunov 最佳化將當前 Buffer 秒數直接映射到碼率檔位。極度抗抖動、幾乎零卡頓，但升檔較保守。</p>
    </div>
    <div class=\"algo-card\" style=\"border-left-color:var(--mpc)\">
      <h3 class=\"c-green\">3. FastMPC（模型預測控制 · SIGCOMM 經典）</h3>
      <p>以最近 5 片調和平均預測頻寬，往前搜尋未來 4 個分片最大化 QoE（畫質 − 4.3×卡頓 − 1.0×切換幅度），綜合體驗最均衡。</p>
    </div>
  </div>

  <div class=\"panel\">
    <h2>🏆 全場景綜合評比總表（QoE 越高越好）</h2>
    <table id=\"summaryTable\"></table>
  </div>

  <div class=\"tabs\" id=\"tabs\"></div>

  <div class=\"panel\">
    <h2 id=\"scTitle\"></h2>
    <div class=\"sc-desc\" id=\"scDesc\"></div>
    <table id=\"scTable\"></table>
  </div>

  <div class=\"panel\">
    <h2>📈 碼率切換軌跡 vs 真實下行頻寬 (kbps)</h2>
    <div class=\"legend\">
      <span class=\"leg\"><span class=\"dot\" style=\"background:var(--bw)\"></span>真實可用頻寬</span>
      <span class=\"leg\"><span class=\"dot\" style=\"background:var(--tput)\"></span>Throughput-EWMA</span>
      <span class=\"leg\"><span class=\"dot\" style=\"background:var(--bola)\"></span>BOLA</span>
      <span class=\"leg\"><span class=\"dot\" style=\"background:var(--mpc)\"></span>FastMPC</span>
    </div>
    <canvas id=\"cBitrate\" height=\"260\"></canvas>
  </div>

  <div class=\"charts-2\">
    <div class=\"panel\">
      <h2>🔋 播放器 Buffer 水位變化 (秒)</h2>
      <canvas id=\"cBuffer\" height=\"240\"></canvas>
    </div>
    <div class=\"panel\">
      <h2>⭐ 累積 QoE 曲線（越高越好）</h2>
      <canvas id=\"cQoe\" height=\"240\"></canvas>
    </div>
  </div>

  <footer>Generated by srs-clj (Pure Clojure HLS/DASH ABR Simulator) · <span id=\"genAt\"></span></footer>
</div>

<script>
const DATA = " json-data ";
const ALGOS = [
  { key:'throughput', label:'Throughput-EWMA', color:'#38bdf8', cls:'c-blue' },
  { key:'bola',       label:'BOLA (Buffer)',   color:'#f59e0b', cls:'c-amber' },
  { key:'mpc',        label:'FastMPC (QoE)',   color:'#22c55e', cls:'c-green' }
];
document.getElementById('genAt').textContent = DATA.generated_at;

function renderSummary() {
  const tbl = document.getElementById('summaryTable');
  let html = '<thead><tr><th>測試場景</th><th class=\"c-blue\">Throughput-EWMA (QoE / 畫質 / 卡頓)</th><th class=\"c-amber\">BOLA (QoE / 畫質 / 卡頓)</th><th class=\"c-green\">FastMPC (QoE / 畫質 / 卡頓)</th></tr></thead><tbody>';
  DATA.scenarios.forEach(sc => {
    const qoes = ALGOS.map(a => sc.results[a.key].qoe);
    const maxQ = Math.max(...qoes);
    html += `<tr><td><b>${sc.name}</b></td>`;
    ALGOS.forEach(a => {
      const r = sc.results[a.key];
      const win = r.qoe === maxQ ? 'best' : '';
      html += `<td class=\"${win}\">${r.qoe.toFixed(1)} <span style=\"color:#94a3b8;font-weight:400\">(${r.avg_kbps}k / ${r.rebuf_s}s)</span></td>`;
    });
    html += '</tr>';
  });
  html += '</tbody>';
  tbl.innerHTML = html;
}

function drawChart(canvasId, seriesList, yUnit, maxYOverride) {
  const cv = document.getElementById(canvasId);
  const dpr = window.devicePixelRatio || 1;
  const W = cv.clientWidth || 560, H = cv.height;
  cv.width = W * dpr; cv.height = H * dpr;
  const ctx = cv.getContext('2d');
  ctx.scale(dpr, dpr);
  ctx.clearRect(0, 0, W, H);
  const pad = { l:52, r:16, t:16, b:28 };
  const pw = W - pad.l - pad.r, ph = H - pad.t - pad.b;

  let minY = 0, maxY = maxYOverride || 10;
  seriesList.forEach(s => s.pts.forEach(p => { if (p.y < minY) minY = p.y; if (p.y > maxY) maxY = p.y; }));
  if (maxY === minY) maxY = minY + 1;
  const maxX = Math.max(...seriesList.flatMap(s => s.pts.map(p => p.x)), 180);

  // Grid
  ctx.strokeStyle = '#1e293b'; ctx.lineWidth = 1; ctx.fillStyle = '#64748b'; ctx.font = '11px ui-monospace,monospace';
  for (let i = 0; i <= 4; i++) {
    const yv = minY + (maxY - minY) * (i / 4);
    const py = pad.t + ph - (ph * i / 4);
    ctx.beginPath(); ctx.moveTo(pad.l, py); ctx.lineTo(W - pad.r, py); ctx.stroke();
    ctx.fillText(Math.round(yv) + yUnit, 6, py + 4);
  }
  for (let i = 0; i <= 6; i++) {
    const xv = Math.round(maxX * i / 6);
    const px = pad.l + pw * i / 6;
    ctx.fillText(xv + 's', px - 10, H - 8);
  }

  seriesList.forEach(s => {
    ctx.beginPath();
    ctx.strokeStyle = s.color;
    ctx.lineWidth = s.width || 2;
    if (s.dash) ctx.setLineDash(s.dash); else ctx.setLineDash([]);
    s.pts.forEach((p, idx) => {
      const px = pad.l + (p.x / maxX) * pw;
      const py = pad.t + ph - ((p.y - minY) / (maxY - minY)) * ph;
      if (idx === 0) ctx.moveTo(px, py); else ctx.lineTo(px, py);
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

  const maxQ = Math.max(...ALGOS.map(a => sc.results[a.key].qoe));
  let html = '<thead><tr><th>演算法</th><th>綜合 QoE</th><th>平均碼率</th><th>總卡頓時間</th><th>卡頓率</th><th>切換次數</th><th>平均 Buffer</th></tr></thead><tbody>';
  ALGOS.forEach(a => {
    const r = sc.results[a.key];
    html += `<tr>
      <td class=\"${a.cls}\"><b>${a.label}</b></td>
      <td class=\"${r.qoe === maxQ ? 'best' : ''}\">${r.qoe.toFixed(1)}</td>
      <td>${r.avg_kbps} kbps</td>
      <td class=\"${r.rebuf_s > 0.5 ? 'bad' : 'best'}\">${r.rebuf_s.toFixed(2)} s</td>
      <td>${r.rebuf_ratio_pct.toFixed(2)}%</td>
      <td>${r.switches}</td>
      <td>${r.avg_buf_s.toFixed(1)} s</td>
    </tr>`;
  });
  html += '</tbody>';
  document.getElementById('scTable').innerHTML = html;

  const bwPts = sc.results.mpc.series.map(p => ({ x: p.t, y: p.bw }));
  drawChart('cBitrate', [
    { color:'#64748b', width:1.6, dash:[5,4], pts: bwPts },
    ...ALGOS.map(a => ({ color:a.color, width:2.2, pts: sc.results[a.key].series.map(p => ({ x:p.t, y:p.br })) }))
  ], 'k', 6500);

  drawChart('cBuffer', ALGOS.map(a => ({
    color:a.color, width:2.2, pts: sc.results[a.key].series.map(p => ({ x:p.t, y:p.buf }))
  })), 's', 32);

  drawChart('cQoe', ALGOS.map(a => ({
    color:a.color, width:2.2, pts: sc.results[a.key].series.map(p => ({ x:p.t, y:p.qoe }))
  })), '', 10);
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
  "Run all 5 downlink scenarios and write `out-path` (default docs/abr-hls-dash-report.html)."
  ([] (generate-report! "docs/abr-hls-dash-report.html"))
  ([^String out-path]
   (let [data (run-all-scenarios)
         html (render-html-report data)]
     (spit out-path html)
     (println (format "[ABR Report] Generated %s (%d bytes)" out-path (count html)))
     data)))
