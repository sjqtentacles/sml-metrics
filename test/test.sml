structure Tests =
struct
  open Harness
  open Metrics

  (* Mirror of the library's deterministic real formatter, used to phrase a few
     expectations without depending on machine real-equality. *)
  fun trimZeros s =
      let
        val n = size s
        fun lastNonZero i =
            if i > 0 andalso String.sub (s, i) = #"0" then lastNonZero (i - 1) else i
        val i = lastNonZero (n - 1)
        val i = if String.sub (s, i) = #"." then i + 1 else i
      in String.substring (s, 0, i + 1) end
  fun fmtReal r =
      let
        val s0 = Real.fmt (StringCvt.FIX (SOME 6)) r
        val s = if String.isPrefix "~" s0
                then "-" ^ String.extract (s0, 1, NONE) else s0
      in trimZeros s end

  (* A registry exposing a single family is the easiest way to golden-check a
     family's rendered block, so several helpers build a one-metric registry. *)

  (* ---------------------------------------------------------------- *)
  fun runAll () =
    let
      (* ===== Counter: behaviour ===== *)
      val () = section "counter behaviour"

      val c = Counter.new {name = "calls_total", help = "Total calls."}
      val () = checkInt "fresh counter series is 0" (0, Counter.value c [])
      val () = (Counter.inc c []; Counter.inc c [])
      val () = checkInt "two incs -> 2" (2, Counter.value c [])
      val () = (Counter.incBy c [] 5)
      val () = checkInt "incBy 5 -> 7" (7, Counter.value c [])
      val () = checkRaises "negative incBy raises"
                 (fn () => Counter.incBy c [] (~1))
      val () = checkInt "value unchanged after failed incBy" (7, Counter.value c [])

      (* independent series per label set *)
      val cl = Counter.new {name = "hits_total", help = "Hits."}
      val () = Counter.incBy cl [("region", "us")] 3
      val () = Counter.incBy cl [("region", "eu")] 4
      val () = checkInt "label series us = 3" (3, Counter.value cl [("region", "us")])
      val () = checkInt "label series eu = 4" (4, Counter.value cl [("region", "eu")])
      val () = checkInt "absent label series = 0"
                 (0, Counter.value cl [("region", "ap")])
      (* series identity is independent of label pair order *)
      val cl2 = Counter.new {name = "pairs_total", help = "Pairs."}
      val () = Counter.incBy cl2 [("a", "1"), ("b", "2")] 10
      val () = checkInt "same series regardless of pair order"
                 (10, Counter.value cl2 [("b", "2"), ("a", "1")])

      (* ===== Counter: golden exposition (vector 1) ===== *)
      val () = section "counter exposition (golden)"
      val http = Counter.new
                   {name = "http_requests_total",
                    help = "The total number of HTTP requests."}
      val () = Counter.incBy http [("method", "post"), ("code", "200")] 1027
      val () = Counter.incBy http [("method", "post"), ("code", "400")] 3
      val regC = Registry.new ()
      val () = Registry.counter regC http
      val counterGolden =
          "# HELP http_requests_total The total number of HTTP requests.\n\
          \# TYPE http_requests_total counter\n\
          \http_requests_total{method=\"post\",code=\"200\"} 1027\n\
          \http_requests_total{method=\"post\",code=\"400\"} 3\n"
      val () = checkString "counter family golden block"
                 (counterGolden, Registry.expose regC)

      (* no-label counter renders without braces *)
      val nl = Counter.new {name = "uptime_total", help = "Uptime ticks."}
      val () = Counter.incBy nl [] 42
      val regNL = Registry.new ()
      val () = Registry.counter regNL nl
      val () = checkString "no-label counter has no braces"
                 ("# HELP uptime_total Uptime ticks.\n\
                  \# TYPE uptime_total counter\n\
                  \uptime_total 42\n",
                  Registry.expose regNL)

      (* ===== Gauge: behaviour ===== *)
      val () = section "gauge behaviour"
      val g = Gauge.new {name = "queue_depth", help = "Items queued."}
      val () = checkString "fresh gauge is 0.0" ("0.0", fmtReal (Gauge.value g []))
      val () = Gauge.set g [] 10.0
      val () = (Gauge.inc g [])
      val () = checkString "set 10 then inc -> 11.0" ("11.0", fmtReal (Gauge.value g []))
      val () = (Gauge.dec g [])
      val () = checkString "dec -> 10.0" ("10.0", fmtReal (Gauge.value g []))
      val () = Gauge.incBy g [] 2.5
      val () = checkString "incBy 2.5 -> 12.5" ("12.5", fmtReal (Gauge.value g []))
      val () = Gauge.decBy g [] 0.5
      val () = checkString "decBy 0.5 -> 12.0" ("12.0", fmtReal (Gauge.value g []))
      val () = Gauge.set g [] (~3.5)
      val () = checkString "negative set renders with leading -"
                 ("-3.5", fmtReal (Gauge.value g []))

      (* ===== Gauge: golden exposition (vector 2) ===== *)
      val () = section "gauge exposition (golden)"
      val temp = Gauge.new
                   {name = "temperature_celsius",
                    help = "Current temperature in Celsius."}
      val () = Gauge.set temp [] 21.5
      val regG = Registry.new ()
      val () = Registry.gauge regG temp
      val gaugeGolden =
          "# HELP temperature_celsius Current temperature in Celsius.\n\
          \# TYPE temperature_celsius gauge\n\
          \temperature_celsius 21.5\n"
      val () = checkString "gauge family golden block"
                 (gaugeGolden, Registry.expose regG)

      (* ===== Histogram: bucket boundary behaviour ===== *)
      val () = section "histogram behaviour"
      val hb = Histogram.new
                 {name = "h_seconds", help = "h.", buckets = [0.1, 0.5, 1.0]}
      (* value exactly equal to a bound falls into that bound's bucket *)
      val () = Histogram.observe hb [] 0.5
      val () = checkIntList "boundary value 0.5 -> cumulative [0,1,1]"
                 ([0, 1, 1], List.map (fn (_, n) => n) (Histogram.bucketCounts hb []))
      val () = Histogram.observe hb [] 0.1
      val () = checkIntList "add 0.1 -> cumulative [1,2,2]"
                 ([1, 2, 2], List.map (fn (_, n) => n) (Histogram.bucketCounts hb []))
      val () = Histogram.observe hb [] 2.0
      val () = checkIntList "add 2.0 (over top) -> cumulative [1,2,2]"
                 ([1, 2, 2], List.map (fn (_, n) => n) (Histogram.bucketCounts hb []))
      val () = checkInt "count is 3" (3, Histogram.count hb [])
      val () = checkString "sum is 2.6" ("2.6", fmtReal (Histogram.sum hb []))
      val () = checkString "bucket bound 1 renders as 1.0"
                 ("1.0", fmtReal (#1 (List.last (Histogram.bucketCounts hb []))))

      (* ===== Histogram: golden exposition (vector 3) ===== *)
      val () = section "histogram exposition (golden)"
      val lat = Histogram.new
                  {name = "request_latency_seconds",
                   help = "Request latency in seconds.",
                   buckets = [0.1, 0.5, 1.0]}
      val () = List.app (Histogram.observe lat [])
                 [0.05, 0.3, 0.5, 0.7, 1.0, 2.0]
      val regH = Registry.new ()
      val () = Registry.histogram regH lat
      val histGolden =
          "# HELP request_latency_seconds Request latency in seconds.\n\
          \# TYPE request_latency_seconds histogram\n\
          \request_latency_seconds_bucket{le=\"0.1\"} 1\n\
          \request_latency_seconds_bucket{le=\"0.5\"} 3\n\
          \request_latency_seconds_bucket{le=\"1.0\"} 5\n\
          \request_latency_seconds_bucket{le=\"+Inf\"} 6\n\
          \request_latency_seconds_sum 4.55\n\
          \request_latency_seconds_count 6\n"
      val () = checkString "histogram family golden block"
                 (histGolden, Registry.expose regH)

      (* histogram with labels: le is appended after the user labels *)
      val () = section "histogram with labels"
      val latL = Histogram.new
                   {name = "rpc_seconds", help = "RPC seconds.",
                    buckets = [0.5, 1.0]}
      val () = Histogram.observe latL [("svc", "auth")] 0.2
      val () = Histogram.observe latL [("svc", "auth")] 0.8
      val regHL = Registry.new ()
      val () = Registry.histogram regHL latL
      val histLGolden =
          "# HELP rpc_seconds RPC seconds.\n\
          \# TYPE rpc_seconds histogram\n\
          \rpc_seconds_bucket{svc=\"auth\",le=\"0.5\"} 1\n\
          \rpc_seconds_bucket{svc=\"auth\",le=\"1.0\"} 2\n\
          \rpc_seconds_bucket{svc=\"auth\",le=\"+Inf\"} 2\n\
          \rpc_seconds_sum{svc=\"auth\"} 1.0\n\
          \rpc_seconds_count{svc=\"auth\"} 2\n"
      val () = checkString "labelled histogram golden block"
                 (histLGolden, Registry.expose regHL)

      (* ===== Label-value escaping ===== *)
      val () = section "label escaping"
      val esc = Gauge.new {name = "build_info", help = "Build."}
      (* value contains: x " y \ z <newline> *)
      val () = Gauge.set esc [("v", "x\"y\\z\n")] 1.0
      val regE = Registry.new ()
      val () = Registry.gauge regE esc
      val escGolden =
          "# HELP build_info Build.\n\
          \# TYPE build_info gauge\n\
          \build_info{v=\"x\\\"y\\\\z\\n\"} 1.0\n"
      val () = checkString "label value escapes \\ \" and newline"
                 (escGolden, Registry.expose regE)

      (* ===== HELP-text escaping (backslash and newline only) ===== *)
      val () = section "help escaping"
      val hh = Counter.new {name = "weird_total", help = "a\\b\nc"}
      val () = Counter.inc hh []
      val regHH = Registry.new ()
      val () = Registry.counter regHH hh
      val () = checkString "help text escapes \\ and newline"
                 ("# HELP weird_total a\\\\b\\nc\n\
                  \# TYPE weird_total counter\n\
                  \weird_total 1\n",
                  Registry.expose regHH)

      (* ===== Full registry (vector 4): families in insertion order ===== *)
      val () = section "full registry exposition (golden)"
      val fC = Counter.new
                 {name = "http_requests_total",
                  help = "The total number of HTTP requests."}
      val () = Counter.incBy fC [("method", "post"), ("code", "200")] 1027
      val () = Counter.incBy fC [("method", "post"), ("code", "400")] 3
      val fG = Gauge.new
                 {name = "temperature_celsius",
                  help = "Current temperature in Celsius."}
      val () = Gauge.set fG [] 21.5
      val fH = Histogram.new
                 {name = "request_latency_seconds",
                  help = "Request latency in seconds.",
                  buckets = [0.1, 0.5, 1.0]}
      val () = List.app (Histogram.observe fH [])
                 [0.05, 0.3, 0.5, 0.7, 1.0, 2.0]
      val reg = Registry.new ()
      val () = Registry.counter reg fC
      val () = Registry.gauge reg fG
      val () = Registry.histogram reg fH
      val fullGolden = counterGolden ^ gaugeGolden ^ histGolden
      val () = checkString "full registry combines families in order"
                 (fullGolden, Registry.expose reg)
      val () = checkString "empty registry exposes empty string"
                 ("", Registry.expose (Registry.new ()))
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
