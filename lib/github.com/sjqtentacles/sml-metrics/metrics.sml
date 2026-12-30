(* metrics.sml — Prometheus-style metrics with text exposition, in pure SML.

   Each metric kind (Counter, Gauge, Histogram) is a *family*: a name, help
   text, and a list of child series keyed by label sets, kept in the order the
   series were first touched.  A Registry holds families in registration order
   and renders the Prometheus text exposition format.

   All structures live inside one opaque [Metrics] structure so the Registry
   can read each family's internal state when rendering, while the public API
   (the METRICS signature) keeps the representations abstract. *)
structure Metrics :> METRICS =
struct
  type labels = (string * string) list
  exception NonMonotonic
  exception Invalid of string

  (* ====================== shared formatting helpers ====================== *)

  (* The shortest decimal digits that read back as [r] (finite, > 0), with
     their exponent: digits d1 d2 .. dn and e stand for d1.d2..dn * 10^e.
     Computed exactly in IntInf, since Real.fromString and Real.fmt are not
     equally accurate in every compiler. *)
  fun shortestDigits r =
      let
        fun pow (b, n) = IntInf.pow (IntInf.fromInt b, n)
        (* r = m * 2^x, where m has 53 bits, or fewer for a subnormal; taken in
           two parts, since adding 0.5 to round is only exact on small ones *)
        val {man, exp} = Real.toManExp r
        val top = man * 134217728.0                                 (* 2^27 *)
        val high = Real.floor top
        val low = Real.floor ((top - Real.fromInt high) * 67108864.0)  (* 2^26 *)
        val m = IntInf.fromInt high * 67108864 + IntInf.fromInt low
        val x = exp - 53
        val (m, x) = if x < ~1074 then (IntInf.div (m, pow (2, ~1074 - x)), ~1074)
                     else (m, x)
        (* in units of 2^(x-2), what reads back as r lies from lo to hi; the
           ends belong to it when m is even *)
        val u = x - 2
        val mid = 4 * m
        val hi = mid + 2
        val lo = if m = pow (2, 52) andalso x > ~1074 then mid - 1 else mid - 2
        val even = IntInf.mod (m, 2) = 0
        (* 10^k <= r < 10^(k+1) *)
        val (num, den) = if u >= 0 then (mid * pow (2, u), 1) else (mid, pow (2, ~u))
        fun len i = size (IntInf.toString i)
        val k = if num >= den then len (IntInf.div (num, den)) - 1
                else let val j = len (IntInf.div (den, num)) - 1
                     in if num * pow (10, j) >= den then ~j else ~j - 1 end
        (* the nearest number of n digits that reads back as r, if any *)
        fun go n =
            let
              val q = k - n + 1
              val p = (if q >= 0 then pow (10, q) else 1)
                      * (if u < 0 then pow (2, ~u) else 1)
              val d = (if q < 0 then pow (10, ~q) else 1)
                      * (if u >= 0 then pow (2, u) else 1)
              fun reads c =
                  let val v = c * p
                  in if even then lo * d <= v andalso v <= hi * d
                     else lo * d < v andalso v < hi * d end
              val f = IntInf.div (mid * d, p)
              val below = mid * d - f * p
              val downFirst = 2 * below < p
                              orelse (2 * below = p andalso IntInf.mod (f, 2) = 0)
              val (first, second) = if downFirst then (f, f + 1) else (f + 1, f)
            in
              if reads first then (first, n)
              else if reads second then (second, n)
              else go (n + 1)
            end
        val (c, n) = go 1
        val digits = IntInf.toString c
        val e = k + size digits - n      (* f + 1 can be 10^n *)
        fun trim i = if i > 1 andalso String.sub (digits, i - 1) = #"0"
                     then trim (i - 1) else i
      in (String.substring (digits, 0, trim (size digits)), e) end

  (* Deterministic real formatting: the shortest digits that read back as the
     same real, always with a decimal point, and a leading '-' (never SML '~')
     so output is byte-identical across compilers.  Magnitudes outside
     1e-17 .. 1e21 use an exponent ("1.0e-20").  Both zeros are "0.0". *)
  fun fmtReal r =
      if Real.isNan r then "NaN"
      else if Real.== (r, 0.0) then "0.0"
      else if r < 0.0 then "-" ^ fmtPos (~r) "Inf"
      else fmtPos r "+Inf"

  and fmtPos r inf =
      if not (Real.isFinite r) then inf
      else
        let
          val (ds, e) = shortestDigits r
          val n = size ds
          fun zeros k = CharVector.tabulate (k, fn _ => #"0")
          fun orZero "" = "0" | orZero s = s
        in
          if e < ~17 orelse e > 20 then
            String.substring (ds, 0, 1) ^ "." ^ orZero (String.extract (ds, 1, NONE)) ^
            "e" ^ (if e < 0 then "-" ^ Int.toString (~e) else "+" ^ Int.toString e)
          else if e < 0 then "0." ^ zeros (~e - 1) ^ ds
          else if n <= e + 1 then ds ^ zeros (e + 1 - n) ^ ".0"
          else String.substring (ds, 0, e + 1) ^ "." ^ String.extract (ds, e + 1, NONE)
        end

  (* ========================= name validation ============================= *)

  fun isAlpha_ c =
      (c >= #"a" andalso c <= #"z") orelse (c >= #"A" andalso c <= #"Z")
      orelse c = #"_"
  fun isDigit c = c >= #"0" andalso c <= #"9"

  fun validName first s =
      s <> "" andalso first (String.sub (s, 0))
      andalso CharVector.all (fn c => first c orelse isDigit c) s

  (* [a-zA-Z_:][a-zA-Z0-9_:]* *)
  fun checkMetricName s =
      if validName (fn c => isAlpha_ c orelse c = #":") s then ()
      else raise Invalid ("metric name: " ^ s)

  (* [a-zA-Z_][a-zA-Z0-9_]*, not starting with the reserved "__", each name
     used once, and none of [reserved]. *)
  fun checkLabels reserved (ls : labels) =
      let
        fun go [] = ()
          | go ((n, _) :: rest) =
              if not (validName isAlpha_ n) then raise Invalid ("label name: " ^ n)
              else if String.isPrefix "__" n orelse List.exists (fn r => r = n) reserved
              then raise Invalid ("reserved label name: " ^ n)
              else if List.exists (fn (m, _) => m = n) rest
              then raise Invalid ("repeated label name: " ^ n)
              else go rest
      in go ls end

  (* ====================== label-set identity / order ===================== *)

  fun cmpPair ((n1, v1), (n2, v2)) =
      case String.compare (n1, n2) of
          EQUAL => String.compare (v1, v2)
        | other => other

  fun insertPair (x, []) = [x]
    | insertPair (x, y :: ys) =
        if cmpPair (x, y) = GREATER then y :: insertPair (x, ys) else x :: y :: ys

  (* To Prometheus a label with an empty value is the same as no label. *)
  fun dropEmpty (ps : labels) = List.filter (fn (_, v) => v <> "") ps

  (* Canonical (sorted) form, used only for series identity — rendering keeps
     the original insertion order of the pairs. *)
  fun canon (ps : labels) = List.foldr insertPair [] (dropEmpty ps)
  fun sameLabels (a, b) = canon a = canon b

  (* ====================== exposition rendering =========================== *)

  (* HELP text escapes backslash and newline (not double-quote). *)
  val escapeHelp =
      String.translate (fn #"\\" => "\\\\" | #"\n" => "\\n" | c => str c)

  (* Label values escape backslash, double-quote and newline. *)
  val escapeVal =
      String.translate
        (fn #"\\" => "\\\\" | #"\"" => "\\\"" | #"\n" => "\\n" | c => str c)

  fun renderLabels [] = ""
    | renderLabels ls =
        let fun pair (n, v) = n ^ "=\"" ^ escapeVal v ^ "\""
        in "{" ^ String.concatWith "," (List.map pair ls) ^ "}" end

  fun header (name, help, typ) =
      "# HELP " ^ name ^ " " ^ escapeHelp help ^ "\n" ^
      "# TYPE " ^ name ^ " " ^ typ ^ "\n"

  (* ============================== Counter =============================== *)

  structure Counter =
  struct
    type t = {name : string, help : string, series : (labels * IntInf.int ref) list ref}

    fun new {name, help} =
        (checkMetricName name; {name = name, help = help, series = ref []})

    fun find ({series, ...} : t) ls =
        let
          fun go [] = NONE
            | go ((l, r) :: rest) = if sameLabels (l, ls) then SOME r else go rest
        in go (!series) end

    fun getOrCreate (t as {series, ...} : t) ls =
        case (checkLabels [] ls; find t ls) of
            SOME r => r
          | NONE => let val r = ref 0
                    in series := !series @ [(dropEmpty ls, r)]; r end

    fun incByInf t ls (n : IntInf.int) =
        if n < 0 then raise NonMonotonic
        else let val r = getOrCreate t ls in r := !r + n end
    fun incBy t ls n = incByInf t ls (IntInf.fromInt n)
    fun inc t ls = incByInf t ls 1
    fun valueInf t ls = case find t ls of SOME r => !r | NONE => 0
    fun value t ls = IntInf.toInt (valueInf t ls)

    fun render ({name, help, series} : t) =
        header (name, help, "counter") ^
        String.concat
          (List.map
             (fn (ls, r) =>
                 name ^ renderLabels ls ^ " " ^ IntInf.toString (!r) ^ "\n")
             (!series))
  end

  (* =============================== Gauge ================================ *)

  structure Gauge =
  struct
    type t = {name : string, help : string, series : (labels * real ref) list ref}

    fun new {name, help} =
        (checkMetricName name; {name = name, help = help, series = ref []})

    fun find ({series, ...} : t) ls =
        let
          fun go [] = NONE
            | go ((l, r) :: rest) = if sameLabels (l, ls) then SOME r else go rest
        in go (!series) end

    fun getOrCreate (t as {series, ...} : t) ls =
        case (checkLabels [] ls; find t ls) of
            SOME r => r
          | NONE => let val r = ref 0.0
                    in series := !series @ [(dropEmpty ls, r)]; r end

    fun set   t ls v = (getOrCreate t ls) := v
    fun incBy t ls v = let val r = getOrCreate t ls in r := !r + v end
    fun decBy t ls v = let val r = getOrCreate t ls in r := !r - v end
    fun inc   t ls   = incBy t ls 1.0
    fun dec   t ls   = decBy t ls 1.0
    fun value t ls   = case find t ls of SOME r => !r | NONE => 0.0

    fun render ({name, help, series} : t) =
        header (name, help, "gauge") ^
        String.concat
          (List.map
             (fn (ls, r) =>
                 name ^ renderLabels ls ^ " " ^ fmtReal (!r) ^ "\n")
             (!series))
  end

  (* ============================= Histogram ============================== *)

  structure Histogram =
  struct
    type hstate = {counts : IntInf.int array, sum : real ref,
                   count : IntInf.int ref}
    type t = {name : string, help : string, bounds : real list,
              series : (labels * hstate) list ref}

    fun sortReal xs =
        let fun ins (x, []) = [x]
              | ins (x, y :: ys) = if Real.<= (x, y) then x :: y :: ys else y :: ins (x, ys)
        in List.foldr ins [] xs end

    (* Sorted finite bounds.  A +Inf bound is dropped: that bucket is implicit. *)
    fun checkBounds buckets =
        let
          val () = if List.exists Real.isNan buckets
                   then raise Invalid "bucket bound is NaN" else ()
          fun distinct (x :: (ys as y :: _)) =
                if Real.== (x, y) then raise Invalid "repeated bucket bound"
                else distinct ys
            | distinct _ = ()
          val sorted = sortReal buckets
        in
          distinct sorted;
          List.filter (fn b => not (Real.== (b, Real.posInf))) sorted
        end

    fun new {name, help, buckets} =
        (checkMetricName name;
         {name = name, help = help, bounds = checkBounds buckets, series = ref []})

    fun find ({series, ...} : t) ls =
        let
          fun go [] = NONE
            | go ((l, st) :: rest) = if sameLabels (l, ls) then SOME st else go rest
        in go (!series) end

    fun getOrCreate (t as {series, bounds, ...} : t) ls =
        case (checkLabels ["le"] ls; find t ls) of
            SOME st => st
          | NONE =>
              let
                val st = {counts = Array.array (length bounds, 0),
                          sum = ref 0.0, count = ref 0}
              in series := !series @ [(dropEmpty ls, st)]; st end

    fun observe (t as {bounds, ...} : t) ls v =
        let
          val {counts, sum, count} = getOrCreate t ls
          fun bump (_, []) = ()
            | bump (i, b :: bs) =
                if Real.<= (v, b) then Array.update (counts, i, Array.sub (counts, i) + 1)
                else bump (i + 1, bs)
        in
          count := !count + 1;
          sum := !sum + v;
          bump (0, bounds)
        end

    (* per-bucket counts -> cumulative counts, in bound order *)
    fun cumulate counts =
        let
          val n = Array.length counts
          fun go (i, acc, out) =
              if i >= n then List.rev out
              else let val a = acc + Array.sub (counts, i) in go (i + 1, a, a :: out) end
        in go (0, 0, []) end

    fun bucketCounts (t as {bounds, ...} : t) ls =
        case find t ls of
            SOME {counts, ...} => ListPair.zip (bounds, List.map IntInf.toInt (cumulate counts))
          | NONE => List.map (fn b => (b, 0)) bounds

    fun countInf t ls = case find t ls of SOME {count, ...} => !count | NONE => 0
    fun count t ls = IntInf.toInt (countInf t ls)
    fun sum   t ls = case find t ls of SOME {sum, ...} => !sum | NONE => 0.0

    fun render ({name, help, bounds, series} : t) =
        let
          fun renderSeries (ls, {counts, sum, count} : hstate) =
              let
                val cums = cumulate counts
                fun bucketLine (b, c) =
                    name ^ "_bucket" ^ renderLabels (ls @ [("le", fmtReal b)]) ^
                    " " ^ IntInf.toString c ^ "\n"
                val finite = String.concat (ListPair.map bucketLine (bounds, cums))
                val inf =
                    name ^ "_bucket" ^ renderLabels (ls @ [("le", "+Inf")]) ^
                    " " ^ IntInf.toString (!count) ^ "\n"
                val sumLine =
                    name ^ "_sum" ^ renderLabels ls ^ " " ^ fmtReal (!sum) ^ "\n"
                val cntLine =
                    name ^ "_count" ^ renderLabels ls ^ " " ^
                    IntInf.toString (!count) ^ "\n"
              in finite ^ inf ^ sumLine ^ cntLine end
        in
          header (name, help, "histogram") ^
          String.concat (List.map renderSeries (!series))
        end
  end

  (* ============================== Registry ============================== *)

  structure Registry =
  struct
    datatype fam = FC of Counter.t | FG of Gauge.t | FH of Histogram.t
    type t = fam list ref

    fun new () = ref []

    (* Every metric name a family writes. *)
    fun names (FC {name, ...}) = [name]
      | names (FG {name, ...}) = [name]
      | names (FH {name, ...}) =
          [name, name ^ "_bucket", name ^ "_sum", name ^ "_count"]

    fun register (r : t) f =
        let
          val taken = List.concat (List.map names (!r))
        in
          case List.find (fn n => List.exists (fn m => m = n) taken) (names f) of
              SOME n => raise Invalid ("already registered: " ^ n)
            | NONE => r := !r @ [f]
        end

    fun counter   r c = register r (FC c)
    fun gauge     r g = register r (FG g)
    fun histogram r h = register r (FH h)

    fun renderFam (FC c) = Counter.render c
      | renderFam (FG g) = Gauge.render g
      | renderFam (FH h) = Histogram.render h

    fun expose (r : t) = String.concat (List.map renderFam (!r))
  end
end
