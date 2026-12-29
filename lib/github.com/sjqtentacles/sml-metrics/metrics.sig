(* metrics.sig — Prometheus-style metrics with text exposition, in pure SML.

   The library provides three metric kinds — Counter, Gauge and Histogram —
   collected by a Registry that renders the Prometheus text exposition format.

   A metric is a *family*: it has a name, help text, and zero or more child
   *series*, each identified by a set of label name/value pairs.  The same
   family can therefore expose several series (e.g. one per HTTP status code).

   Determinism: all real-valued numbers (gauge values, histogram sums and
   bucket upper bounds) are rendered as the shortest decimal that reads back as
   the same real, with a forced decimal point, so that output is byte-identical
   under MLton and Poly/ML.  Thus an upper bound of 1 renders as `le="1.0"`,
   and a gauge of 21.5 renders as `21.5`.  Magnitudes below 1e-17 or from 1e21
   up use an exponent (`1.0e-20`); the other values are `NaN`, `+Inf`, `-Inf`.
   Counter values and histogram bucket/observation counts are integers of any
   size. *)
signature METRICS =
sig
  (* A label set: name/value pairs.  Pairs are kept in the order supplied and
     rendered in that order; a series' identity is independent of pair order.
     A pair with an empty value is the same as no pair, and is not rendered. *)
  type labels = (string * string) list

  (* Raised by Counter operations that would break monotonicity (a negative
     increment). *)
  exception NonMonotonic

  (* Raised for input that would make [expose] write text Prometheus rejects:
     - by [new], a metric name outside [a-zA-Z_:][a-zA-Z0-9_:]*, or a bucket
       bound that is NaN or given twice;
     - by every operation that updates a series, a label name outside
       [a-zA-Z_][a-zA-Z0-9_]*, one starting with "__", one given twice, or "le"
       on a histogram;
     - by registering a family whose name is already in the registry (a
       histogram also takes its _bucket, _sum and _count names). *)
  exception Invalid of string

  structure Counter :
    sig
      type t
      (* A new counter family. *)
      val new   : {name : string, help : string} -> t
      (* Increment the series for [labels] by 1 (creating it at 0 if absent). *)
      val inc   : t -> labels -> unit
      (* Increment by a non-negative amount; raises [NonMonotonic] if negative. *)
      val incBy : t -> labels -> int -> unit
      (* Current value of the series for [labels] (0 if it does not exist).
         Raises [Overflow] if it does not fit an [int]; see [valueInf]. *)
      val value : t -> labels -> int
      (* [incBy] and [value] without a size limit. *)
      val incByInf : t -> labels -> IntInf.int -> unit
      val valueInf : t -> labels -> IntInf.int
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
         are sorted ascending and an implicit +Inf bucket is always added (a +Inf
         in the list is dropped). *)
      val new          : {name : string, help : string, buckets : real list} -> t
      (* Observe a value into the series for [labels]. *)
      val observe      : t -> labels -> real -> unit
      (* Total number of observations in the series for [labels].  Raises
         [Overflow] if it does not fit an [int]; see [countInf]. *)
      val count        : t -> labels -> int
      val countInf     : t -> labels -> IntInf.int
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
