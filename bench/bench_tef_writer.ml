(* Estimates the cost of formatting TEF events with [Printf] vs hand-written
   emitters, and the cost of the exporter's global lock with several domains.

   Variants of "emit a duration event":
   - [printf_old]: pre-optimisation writer (copied): %.2f floats, per-char
     closure in string escaping, Printf everywhere
   - [writer]: current [Trace_tef.Writer] (int ns, fractional µs, still Printf)
   - [hand]: prototype with hand-written int printing and no Printf


  NOTE: this is pure claude vibe, yep *)

let pf = Printf.printf
let args2 : (string * Trace_core.user_data) list = [ "i", `Int 1; "j", `Int 2 ]
let name = "inner.loop"

module Old = struct
  let char = Buffer.add_char
  let raw_string = Buffer.add_string

  let str_val (buf : Buffer.t) (s : string) =
    char buf '"';
    let encode_char c =
      match c with
      | '"' -> raw_string buf {|\"|}
      | '\\' -> raw_string buf {|\\|}
      | '\n' -> raw_string buf {|\n|}
      | '\b' -> raw_string buf {|\b|}
      | '\r' -> raw_string buf {|\r|}
      | '\t' -> raw_string buf {|\t|}
      | _ when Char.code c <= 0x1f ->
        raw_string buf {|\u00|};
        Printf.bprintf buf "%02x" (Char.code c)
      | c -> char buf c
    in
    String.iter encode_char s;
    char buf '"'

  let pp_user_data_ (out : Buffer.t) : Trace_core.user_data -> unit = function
    | `None -> raw_string out "null"
    | `Int i -> Printf.bprintf out "%d" i
    | `Bool b -> Printf.bprintf out "%b" b
    | `String s -> str_val out s
    | `Float f -> Printf.bprintf out "%g" f

  let emit_args_o_ ppv (out : Buffer.t) args : unit =
    if args <> [] then (
      Printf.bprintf out {json|,"args": {|json};
      List.iteri
        (fun i (n, value) ->
          if i > 0 then raw_string out ",";
          Printf.bprintf out {json|"%s":%a|json} n ppv value)
        args;
      char out '}'
    )

  let emit_duration_event ~pid ~tid ~name ~start ~end_ ~args buf : unit =
    let dur = end_ -. start in
    let ts = start in
    Printf.bprintf buf
      {json|{"pid":%d,"cat":"","tid": %d,"dur": %.2f,"ts": %.2f,"name":%a,"ph":"X"%a}|json}
      pid tid dur ts str_val name
      (emit_args_o_ pp_user_data_)
      args
end

module Hand = struct
  let digits = "0123456789"

  (* write a non-negative-or-negative int without allocating *)
  let add_int (buf : Buffer.t) (n : int) =
    if n = 0 then
      Buffer.add_char buf '0'
    else if n = min_int then
      Buffer.add_string buf (string_of_int n)
    else (
      let n =
        if n < 0 then (
          Buffer.add_char buf '-';
          -n
        ) else
          n
      in
      let rec pow p =
        if p <= n / 10 then
          pow (p * 10)
        else
          p
      in
      let p = ref (pow 1) in
      let n = ref n in
      while !p > 0 do
        Buffer.add_char buf (String.unsafe_get digits (!n / !p));
        n := !n mod !p;
        p := !p / 10
      done
    )

  let str_val buf s =
    (* names here need no escaping: fast path only *)
    Buffer.add_char buf '"';
    Buffer.add_string buf s;
    Buffer.add_char buf '"'

  let add_value buf : Trace_core.user_data -> unit = function
    | `Int i -> add_int buf i
    | `String s -> str_val buf s
    | `Bool b ->
      Buffer.add_string buf
        (if b then
           "true"
         else
           "false")
    | `None -> Buffer.add_string buf "null"
    | `Float f -> Buffer.add_string buf (Printf.sprintf "%g" f)

  (* same output as [Trace_tef.Writer]'s µs printing *)
  let add_us_of_ns buf ns =
    let us = ns / 1000 in
    add_int buf us;
    let frac = ns - (us * 1000) in
    if frac <> 0 then (
      Buffer.add_char buf '.';
      let d1 = frac / 100 in
      Buffer.add_char buf (String.unsafe_get digits d1);
      let frac = frac - (d1 * 100) in
      if frac <> 0 then (
        let d2 = frac / 10 in
        Buffer.add_char buf (String.unsafe_get digits d2);
        let d3 = frac - (d2 * 10) in
        if d3 <> 0 then Buffer.add_char buf (String.unsafe_get digits d3)
      )
    )

  let emit_duration_event ~pid ~tid ~name ~start_ns ~end_ns ~args buf : unit =
    let ts = start_ns in
    let dur = end_ns - start_ns in
    Buffer.add_string buf {|{"pid":|};
    add_int buf pid;
    Buffer.add_string buf {|,"cat":"","tid": |};
    add_int buf tid;
    Buffer.add_string buf {|,"dur": |};
    add_us_of_ns buf dur;
    Buffer.add_string buf {|,"ts": |};
    add_us_of_ns buf ts;
    Buffer.add_string buf {|,"name":|};
    str_val buf name;
    Buffer.add_string buf {|,"ph":"X"|};
    if args <> [] then (
      Buffer.add_string buf {|,"args": {|};
      List.iteri
        (fun i (k, v) ->
          if i > 0 then Buffer.add_char buf ',';
          Buffer.add_char buf '"';
          Buffer.add_string buf k;
          Buffer.add_string buf {|":|};
          add_value buf v)
        args;
      Buffer.add_char buf '}'
    );
    Buffer.add_char buf '}'
end

let time_s f =
  let t0 = Unix.gettimeofday () in
  f ();
  Unix.gettimeofday () -. t0

(* median of [reps] runs of [n] iterations, in ns/iter *)
let measure ?(reps = 7) ~n f : float =
  let times =
    Array.init reps (fun _ ->
        time_s (fun () ->
            for _ = 1 to n do
              f ()
            done))
  in
  Array.sort compare times;
  times.(reps / 2) *. 1e9 /. float n

let bench_format ~label ~args =
  let n = 1_000_000 in
  let buf = Buffer.create 256 in
  (* ns timestamps with sub-µs digits; [Old] gets the same values in µs *)
  let start_ns = 123_456_789_123 and end_ns = 123_456_999_623 in
  let old () =
    Buffer.clear buf;
    Old.emit_duration_event ~pid:2 ~tid:3 ~name
      ~start:(float start_ns /. 1e3)
      ~end_:(float end_ns /. 1e3)
      ~args buf
  and writer () =
    Buffer.clear buf;
    Trace_tef.Writer.emit_duration_event ~pid:2 ~tid:3 ~name ~start_ns ~end_ns
      ~args buf
  and hand () =
    Buffer.clear buf;
    Hand.emit_duration_event ~pid:2 ~tid:3 ~name ~start_ns ~end_ns ~args buf
  in
  (* sanity: [writer] and [hand] must print the same JSON *)
  writer ();
  let s_writer = Buffer.contents buf in
  hand ();
  assert (s_writer = Buffer.contents buf);
  let old_ns = measure ~n old in
  let new_ns = measure ~n writer in
  let hand_ns = measure ~n hand in
  pf
    "%-22s printf_old %6.0f ns   writer %6.0f ns   hand %6.0f ns   (hand = \
     %.1fx vs old, %.1fx vs writer)\n\
     %!"
    label old_ns new_ns hand_ns (old_ns /. hand_ns) (new_ns /. hand_ns)

(* many domains pushing through one exporter (to /dev/null) *)
let bench_exporter ~domains =
  let total = 400_000 in
  let per = total / domains in
  let oc = open_out "/dev/null" in
  let e =
    Trace_tef.Exporter.of_out_channel ~close_channel:true ~jsonl:true oc
  in
  let json = Buffer.create 128 in
  Trace_tef.Writer.emit_duration_event ~pid:2 ~tid:3 ~name ~start_ns:1_000
    ~end_ns:5_500 ~args:args2 json;
  let work () =
    for _ = 1 to per do
      e.on_json json
    done
  in
  let t =
    time_s (fun () ->
        let ds = List.init domains (fun _ -> Domain.spawn work) in
        List.iter Domain.join ds)
  in
  e.close ();
  pf "exporter, %d domain(s): %6.0f ns/event (wall, %d events)\n%!" domains
    (t *. 1e9 /. float (per * domains))
    (per * domains)

let () =
  bench_format ~label:"duration, no args" ~args:[];
  bench_format ~label:"duration, 2 int args" ~args:args2;
  List.iter (fun domains -> bench_exporter ~domains) [ 1; 2; 4 ]
