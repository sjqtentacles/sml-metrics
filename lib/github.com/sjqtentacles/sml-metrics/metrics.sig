(* metrics.sig — Prometheus-style metrics with text exposition, in pure SML.

   The library provides three metric kinds — Counter, Gauge and Histogram —
   collected by a Registry that renders the Prometheus text exposition format.

   A metric is a *family*: it has a name, help text, and zero or more child
   *series*, each identified by a set of label name/value pairs.  The same
   family can therefore expose several series (e.g. one per HTTP status code).

   Determinism: all real-valued numbers (gauge values, histogram sums and
   bucket upper bounds) are rendered with a forced decimal point so that output
   is byte-identical under MLton and Poly/ML.  Thus an upper bound of 1 renders
   as `le="1.0"`, and a gauge of 21.5 renders as `21.5`.  Counter values and
   histogram bucket/observation counts are integers. *)
signature METRICS =
sig
  (* A label set: name/value pairs.  Pairs are kept in the order supplied and
     rendered in that order; a series' identity is independent of pair order. *)
  type labels = (string * string) list

  (* Raised by Counter operations that would break monotonicity (a negative
     increment). *)
  exception NonMonotonic

  structure Counter :
    sig
      type t
      (* A new counter family. *)
      val new   : {name : string, help : string} -> t
      (* Increment the series for [labels] by 1 (creating it at 0 if absent). *)
      val inc   : t -> labels -> unit
      (* Increment by a non-negative amount; raises [NonMonotonic] if negative. *)
      val incBy : t -> labels -> int -> unit
      (* Current value of the series for [labels] (0 if it does not exist). *)
      val value : t -> labels -> int
    end

  structure Gauge :
    sig
      type t
      (* A new gauge family. *)
      val new   : {name : string, help : string} -> t
      (* Set the series for [labels] to an exact value. *)
      val set   : t -> labels -> real -> unit
      (* Increment / decrement the series for [labels] by 1.0. *)
      val inc   : t -> labels -> unit
      val dec   : t -> labels -> unit
      (* Increment / decrement by an arbitrary real amount. *)
      val incBy : t -> labels -> real -> unit
      val decBy : t -> labels -> real -> unit
      (* Current value of the series for [labels] (0.0 if it does not exist). *)
      val value : t -> labels -> real
    end

  structure Histogram :
    sig
      type t
      (* A new histogram family.  [buckets] are the finite upper bounds; they
         are sorted ascending and an implicit +Inf bucket is always added. *)
      val new          : {name : string, help : string, buckets : real list} -> t
      (* Observe a value into the series for [labels]. *)
      val observe      : t -> labels -> real -> unit
      (* Total number of observations in the series for [labels]. *)
      val count        : t -> labels -> int
      (* Sum of all observed values in the series for [labels]. *)
      val sum          : t -> labels -> real
      (* Cumulative counts paired with each finite upper bound (le semantics:
         an observation counts in every bucket whose bound is >= its value). *)
      val bucketCounts : t -> labels -> (real * int) list
    end

  structure Registry :
    sig
      type t
      (* A new, empty registry. *)
      val new        : unit -> t
      (* Register a metric family.  Families are exposed in registration
         (insertion) order. *)
      val counter    : t -> Counter.t -> unit
      val gauge      : t -> Gauge.t -> unit
      val histogram  : t -> Histogram.t -> unit
      (* Render the Prometheus text exposition format for all families. *)
      val expose     : t -> string
    end
end
