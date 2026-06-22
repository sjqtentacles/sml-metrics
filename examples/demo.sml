(* demo.sml — build a small registry deterministically and print the
   Prometheus text exposition.  Run with `make example`. *)

open Metrics

val () =
  let
    (* A counter family with two label series. *)
    val requests =
        Counter.new {name = "http_requests_total",
                     help = "The total number of HTTP requests."}
    val () = Counter.incBy requests [("method", "post"), ("code", "200")] 1027
    val () = Counter.incBy requests [("method", "post"), ("code", "400")] 3

    (* A label-free gauge. *)
    val temperature =
        Gauge.new {name = "temperature_celsius",
                   help = "Current temperature in Celsius."}
    val () = Gauge.set temperature [] 21.5

    (* A histogram with three finite buckets. *)
    val latency =
        Histogram.new {name = "request_latency_seconds",
                       help = "Request latency in seconds.",
                       buckets = [0.1, 0.5, 1.0]}
    val () = List.app (Histogram.observe latency [])
               [0.05, 0.3, 0.5, 0.7, 1.0, 2.0]

    val reg = Registry.new ()
    val () = Registry.counter reg requests
    val () = Registry.gauge reg temperature
    val () = Registry.histogram reg latency
  in
    print (Registry.expose reg)
  end
