# srs-clj

A clean-room Clojure rewrite of [ossrs/srs](https://github.com/ossrs/srs) (Simple Realtime Server) powered by **Java 21 Virtual Threads** and pure Clojure protocol codecs.

## Features

- **RTMP 1.0 Server** — Simple Handshake, Chunk Stream (`fmt 0/1/2/3`, extended timestamps, dynamic chunk size), pure Clojure AMF0 codec, publish/play state machine, and SRS-style GOP Cache (metadata, AVC/HEVC/AAC sequence headers, instant startup).
- **HTTP-FLV Live Streaming** — Low-latency `GET /<app>/<stream>.flv` with FLV muxing, timestamp rebasing, and CORS headers.
- **HLS Live Streaming** — Pure Clojure MPEG-TS muxer (MPEG-2 CRC32, PAT/PMT, H.264 AVCC→Annex-B, AAC→ADTS, PES/PCR) serving rolling `GET /<app>/<stream>.m3u8` playlists and `GET /<app>/<stream>-<seq>.ts` segments from memory.
- **SRS-Compatible HTTP WebHooks** — `on_publish`, `on_unpublish`, `on_play`, `on_stop` JSON callbacks (`{"code": 0}` allow gate for publish/play, async notifications for unpublish/stop).
- **SRS-Compatible HTTP Status API** — `/api/v1/versions`, `/api/v1/summaries`, `/api/v1/streams`, `/api/v1/clients`.
- **Embedded nREPL** — Live runtime inspection and operations (`srs.repl/status`, `streams`, `clients`, `gop-info`, `hls-info`, `hooks`, `set-hooks!`, `drop-publisher!`).

## Architecture

| Namespace | Responsibility |
| --- | --- |
| `srs.rtmp.amf0` | Pure Clojure AMF0 encoder/decoder |
| `srs.rtmp.handshake` | RTMP 1.0 Simple Handshake (server & client) |
| `srs.rtmp.chunk` | RTMP Chunk Stream layer |
| `srs.rtmp.protocol` | Protocol Control, User Control, Command, and Data messages |
| `srs.rtmp.session` / `server` | Virtual-thread per-connection RTMP server |
| `srs.core.gop-cache` | Metadata, AVC/HEVC/AAC sequence header & keyframe GOP cache |
| `srs.core.hub` | Live Stream Hub (`SrsLiveSource` equivalent) with bounded player queues |
| `srs.flv.muxer` | FLV container header & tag muxer |
| `srs.hls.ts-muxer` | 188-byte MPEG-TS muxer (PAT/PMT/PES/PCR, Annex-B, ADTS) |
| `srs.hls.segmenter` | Keyframe-aligned in-memory HLS `.m3u8` / `.ts` segmenter |
| `srs.http.flv` | HTTP Media Server (HTTP-FLV + HLS) |
| `srs.http.hooks` | SRS-compatible HTTP WebHooks |
| `srs.http.api` | SRS-compatible JSON Status API |
| `srs.repl` | Embedded nREPL server & live inspection helpers |

## Requirements

- Java 21+
- Clojure CLI (`clj` / `clojure`)

## Quick Start

### Start the server

```bash
clojure -M:run
# Custom ports & options:
clojure -M:run \
  --rtmp-port 19350 \
  --http-port 19850 \
  --http-flv-port 18080 \
  --nrepl-port 17888 \
  --hls-fragment-ms 2000 \
  --hls-window 5
```

### Publish a live stream with FFmpeg

```bash
ffmpeg -re -f lavfi -i testsrc2=size=1280x720:rate=30 -f lavfi -i sine=frequency=440 \
  -c:v libx264 -preset ultrafast -tune zerolatency -pix_fmt yuv420p -g 30 \
  -c:a aac -b:a 64k -f flv rtmp://127.0.0.1:19350/live/livestream
```

### Play via RTMP, HTTP-FLV, or HLS

```bash
# RTMP
ffplay -fflags nobuffer -flags low_delay rtmp://127.0.0.1:19350/live/livestream

# HTTP-FLV
ffplay -fflags nobuffer -flags low_delay http://127.0.0.1:18080/live/livestream.flv

# HLS
ffplay http://127.0.0.1:18080/live/livestream.m3u8
```

### Configure WebHooks

```bash
clojure -M:run \
  --hook-on-publish http://127.0.0.1:9000/api/hooks/publish \
  --hook-on-unpublish http://127.0.0.1:9000/api/hooks/unpublish \
  --hook-on-play http://127.0.0.1:9000/api/hooks/play \
  --hook-on-stop http://127.0.0.1:9000/api/hooks/stop
```

Callback endpoints receive SRS-compatible JSON (`action`, `client_id`, `ip`, `app`, `stream`, `param`, `tcUrl`) and should respond with HTTP `200` and `{"code": 0}` to allow.

### Inspect live state via nREPL

Connect to the nREPL port (auto-written to `.nrepl-port`):

```clojure
(srs.repl/status)
(srs.repl/streams)
(srs.repl/clients)
(srs.repl/gop-info "/live/livestream")
(srs.repl/hls-info "/live/livestream")
(srs.repl/hooks)
(srs.repl/set-hooks! {:on-publish "http://127.0.0.1:9000/hook"})
```

### Run tests

```bash
clojure -M:test
```
