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

  (* ====================== shared formatting helpers ====================== *)

  (* Strip trailing zeros from a fixed-point string, keeping the decimal point
     and at least one fractional digit (e.g. "21.500000" -> "21.5",
     "100.000000" -> "100.0"). *)
  fun trimZeros s =
      let
        val n = size s
        fun lastNonZero i =
            if i > 0 andalso String.sub (s, i) = #"0" then lastNonZero (i - 1) else i
        val i = lastNonZero (n - 1)
        val i = if String.sub (s, i) = #"." then i + 1 else i
      in String.substring (s, 0, i + 1) end

  (* Deterministic real formatting: always shows a decimal point and uses a
     leading '-' (never SML '~') so output is byte-identical across compilers. *)
  fun fmtReal r =
      let
        val s0 = Real.fmt (StringCvt.FIX (SOME 6)) r
        val s = if String.isPrefix "~" s0
                then "-" ^ String.extract (s0, 1, NONE) else s0
      in trimZeros s end

  (* ====================== label-set identity / order ===================== *)

  fun cmpPair ((n1, v1), (n2, v2)) =
      case String.compare (n1, n2) of
          EQUAL => String.compare (v1, v2)
        | other => other

  fun insertPair (x, []) = [x]
    | insertPair (x, y :: ys) =
        if cmpPair (x, y) = GREATER then y :: insertPair (x, ys) else x :: y :: ys

  (* Canonical (sorted) form, used only for series identity — rendering keeps
     the original insertion order of the pairs. *)
  fun canon (ps : labels) = List.foldr insertPair [] ps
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
    type t = {name : string, help : string, series : (labels * int ref) list ref}

    fun new {name, help} = {name = name, help = help, series = ref []}

    fun find ({series, ...} : t) ls =
        let
          fun go [] = NONE
            | go ((l, r) :: rest) = if sameLabels (l, ls) then SOME r else go rest
        in go (!series) end

    fun getOrCreate (t as {series, ...} : t) ls =
        case find t ls of
            SOME r => r
          | NONE => let val r = ref 0 in series := !series @ [(ls, r)]; r end

    fun inc t ls = let val r = getOrCreate t ls in r := !r + 1 end
    fun incBy t ls n =
        if n < 0 then raise NonMonotonic
        else let val r = getOrCreate t ls in r := !r + n end
    fun value t ls = case find t ls of SOME r => !r | NONE => 0

    fun render ({name, help, series} : t) =
        header (name, help, "counter") ^
        String.concat
          (List.map
             (fn (ls, r) =>
                 name ^ renderLabels ls ^ " " ^ Int.toString (!r) ^ "\n")
             (!series))
  end

  (* =============================== Gauge ================================ *)

  structure Gauge =
  struct
    type t = {name : string, help : string, series : (labels * real ref) list ref}

    fun new {name, help} = {name = name, help = help, series = ref []}

    fun find ({series, ...} : t) ls =
        let
          fun go [] = NONE
            | go ((l, r) :: rest) = if sameLabels (l, ls) then SOME r else go rest
        in go (!series) end

    fun getOrCreate (t as {series, ...} : t) ls =
        case find t ls of
            SOME r => r
          | NONE => let val r = ref 0.0 in series := !series @ [(ls, r)]; r end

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
    type hstate = {counts : int array, sum : real ref, count : int ref}
    type t = {name : string, help : string, bounds : real list,
              series : (labels * hstate) list ref}

    fun sortReal xs =
        let fun ins (x, []) = [x]
              | ins (x, y :: ys) = if Real.<= (x, y) then x :: y :: ys else y :: ins (x, ys)
        in List.foldr ins [] xs end

    fun new {name, help, buckets} =
        {name = name, help = help, bounds = sortReal buckets, series = ref []}

    fun find ({series, ...} : t) ls =
        let
          fun go [] = NONE
            | go ((l, st) :: rest) = if sameLabels (l, ls) then SOME st else go rest
        in go (!series) end

    fun getOrCreate (t as {series, bounds, ...} : t) ls =
        case find t ls of
            SOME st => st
          | NONE =>
              let
                val st = {counts = Array.array (length bounds, 0),
                          sum = ref 0.0, count = ref 0}
              in series := !series @ [(ls, st)]; st end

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
            SOME {counts, ...} => ListPair.zip (bounds, cumulate counts)
          | NONE => List.map (fn b => (b, 0)) bounds

    fun count t ls = case find t ls of SOME {count, ...} => !count | NONE => 0
    fun sum   t ls = case find t ls of SOME {sum, ...} => !sum | NONE => 0.0

    fun render ({name, help, bounds, series} : t) =
        let
          fun renderSeries (ls, {counts, sum, count} : hstate) =
              let
                val cums = cumulate counts
                fun bucketLine (b, c) =
                    name ^ "_bucket" ^ renderLabels (ls @ [("le", fmtReal b)]) ^
                    " " ^ Int.toString c ^ "\n"
                val finite = String.concat (ListPair.map bucketLine (bounds, cums))
                val inf =
                    name ^ "_bucket" ^ renderLabels (ls @ [("le", "+Inf")]) ^
                    " " ^ Int.toString (!count) ^ "\n"
                val sumLine =
                    name ^ "_sum" ^ renderLabels ls ^ " " ^ fmtReal (!sum) ^ "\n"
                val cntLine =
                    name ^ "_count" ^ renderLabels ls ^ " " ^ Int.toString (!count) ^ "\n"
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
    fun counter   (r : t) c = r := !r @ [FC c]
    fun gauge     (r : t) g = r := !r @ [FG g]
    fun histogram (r : t) h = r := !r @ [FH h]

    fun renderFam (FC c) = Counter.render c
      | renderFam (FG g) = Gauge.render g
      | renderFam (FH h) = Histogram.render h

    fun expose (r : t) = String.concat (List.map renderFam (!r))
  end
end
