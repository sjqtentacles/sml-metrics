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

      (* ===== Real formatting ===== *)
      val () = section "real formatting"
      fun lines s = String.tokens (fn c => c = #"\n") s
      fun gaugeText v =
          let
            val g = Gauge.new {name = "g", help = "g"}
            val r = Registry.new ()
          in
            Gauge.set g [] v; Registry.gauge r g;
            String.extract (List.last (lines (Registry.expose r)), 2, NONE)
          end
      fun shows (v, s) = checkString ("renders " ^ s) (s, gaugeText v)
      val zero = Gauge.value (Gauge.new {name = "z", help = "z"}) []
      val () = List.app shows
        [(1E~7, "0.0000001"), (1.23456789, "1.23456789"), (~1.5E~9, "-0.0000000015"),
         (1.0 / 3.0, "0.3333333333333333"), (0.1 + 0.2, "0.30000000000000004"),
         (100.0, "100.0"), (123456.75, "123456.75"), (999999999.5, "999999999.5"),
         (1E~17, "0.00000000000000001"), (1E~18, "1.0e-18"), (~1.25E~20, "-1.25e-20"),
         (1E20, "100000000000000000000.0"), (1E21, "1.0e+21"),
         (~2.5E300, "-2.5e+300"), (Real.maxFinite, "1.7976931348623157e+308"),
         (Real.posInf, "+Inf"), (Real.negInf, "-Inf"), (zero / zero, "NaN"),
         (~1.0 * zero, "0.0")]
      (* digits that Real.fromString or Real.fmt of one compiler gets wrong;
         given as m * 2^e so that no literal has to be read *)
      fun times2 (r, e) = if e = 0 then r
                          else if e > 0 then times2 (r * 2.0, e - 1)
                          else times2 (r / 2.0, e + 1)
      val () = List.app (fn (m, e, s) => shows (times2 (Real.fromLargeInt m, e), s))
        [(1, ~792, "3.8392238435728152e-239"), (1, ~990, "9.556619453472961e-299"),
         (1, ~987, "7.645295562778369e-298"), (1, ~1074, "5.0e-324"),
         (1, ~1022, "2.2250738585072014e-308"), (1, ~44, "0.00000000000005684341886080802"),
         (7976991766744273, ~57, "0.05535149954177999"),
         (5907362807030449, 166, "5.525517065460915e+65"),
         (4938271560493825, ~2, "1234567890123456.2"),
         (4938271560493827, ~2, "1234567890123456.8"), (1, 70, "1.1805916207174113e+21")]

      (* ===== Large counts ===== *)
      val () = section "counts past 2^31"
      val big = Counter.new {name = "big_total", help = "b"}
      val () = Counter.incBy big [] 2147483647
      val () = checkInt "value 2^31 - 1" (2147483647, Counter.value big [])
      val () = Counter.inc big []
      val regBig = Registry.new ()
      val () = Registry.counter regBig big
      val () = checkString "2^31 is exposed"
                 ("big_total 2147483648", List.last (lines (Registry.expose regBig)))
      val () = checkString "valueInf"
                 ("2147483648", IntInf.toString (Counter.valueInf big []))
      val () = Counter.incByInf big [] (IntInf.pow (10, 30))
      val () = checkString "incByInf"
                 ("1000000000000000000002147483648", IntInf.toString (Counter.valueInf big []))
      val () = checkRaises "value that does not fit" (fn () => Counter.value big [])
      val () = check "negative incByInf"
                 ((Counter.incByInf big [] (~1); false) handle NonMonotonic => true)
      val () = checkString "histogram countInf"
                 ("3", IntInf.toString (Histogram.countInf hb []))

      (* ===== Rejected input ===== *)
      val () = section "invalid names, labels and buckets"
      fun invalid name f =
          check name ((ignore (f ()); false) handle Invalid _ => true | _ => false)
      fun newC n = Counter.new {name = n, help = ""}
      fun newG n = Gauge.new {name = n, help = ""}
      fun newH (n, bs) = Histogram.new {name = n, help = "", buckets = bs}
      val () = List.app (fn n => invalid ("counter name \"" ^ n ^ "\"") (fn () => newC n))
                 ["", "a b", "1a", "a-b", "a\n", "\195\169"]
      val () = invalid "gauge name" (fn () => newG "a b")
      val () = invalid "histogram name" (fn () => newH ("a b", [1.0]))
      val () = check "good names"
                 (List.all (fn n => (newC n; true) handle _ => false)
                    ["a", "_a", ":a:b", "A9_z", "a1"])
      val c1 = newC "c1"
      val h1 = newH ("h1", [0.5])
      val () = List.app
                 (fn (what, ls) => invalid ("label " ^ what) (fn () => Counter.inc c1 ls))
                 [("empty name", [("", "x")]), ("with a colon", [("a:b", "x")]),
                  ("with a space", [("a b", "x")]), ("starting with a digit", [("1", "x")]),
                  ("starting with __", [("__name__", "x")]),
                  ("given twice", [("a", "1"), ("b", "2"), ("a", "3")]),
                  ("bad name, empty value", [("a b", "")])]
      val () = invalid "gauge label" (fn () => Gauge.set (newG "g1") [("a b", "x")] 1.0)
      val () = invalid "le on a histogram"
                 (fn () => Histogram.observe h1 [("le", "9")] 0.2)
      val () = check "le on a counter is allowed"
                 ((Counter.inc c1 [("le", "9")]; true) handle _ => false)
      val () = invalid "NaN bucket" (fn () => newH ("h", [1.0, zero / zero, 0.5]))
      val () = invalid "repeated bucket" (fn () => newH ("h", [1.0, 2.0, 1.0]))
      val hInf = newH ("h", [Real.posInf, 1.0])
      val () = checkInt "+Inf bucket is implicit"
                 (1, List.length (Histogram.bucketCounts hInf []))

      val r1 = Registry.new ()
      val () = Registry.counter r1 c1
      val () = invalid "same family twice" (fn () => Registry.counter r1 c1)
      val () = invalid "same name, other kind" (fn () => Registry.gauge r1 (newG "c1"))
      val () = Registry.histogram r1 h1
      val () = List.app
                 (fn n => invalid ("taken by a histogram: " ^ n)
                            (fn () => Registry.counter r1 (newC n)))
                 ["h1", "h1_bucket", "h1_sum", "h1_count"]
      val () = Registry.gauge r1 (newG "h2_sum")
      val () = invalid "histogram needs a taken name"
                 (fn () => Registry.histogram r1 (newH ("h2", [1.0])))
      val () = checkInt "rejected families are not exposed"
                 (3, List.length (List.filter (String.isPrefix "# TYPE")
                                              (lines (Registry.expose r1))))

      (* ===== Empty label values ===== *)
      val () = section "empty label value = no label"
      val ce = newC "ce"
      val () = Counter.inc ce [("a", "")]
      val () = Counter.inc ce []
      val () = Counter.inc ce [("b", "1"), ("a", "")]
      val () = checkInt "same series" (2, Counter.value ce [("z", "")])
      val regEmpty = Registry.new ()
      val () = Registry.counter regEmpty ce
      val () = checkStringList "rendered without the empty label"
                 (["# HELP ce ", "# TYPE ce counter", "ce 2", "ce{b=\"1\"} 1"],
                  lines (Registry.expose regEmpty))
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
