let char = Buffer.add_char
let raw_string = Buffer.add_string

open struct
  (* does this byte need escaping (or utf8 handling)? *)
  let[@inline] special_char c =
    c = '"' || c = '\\' || Char.code c < 0x20 || Char.code c >= 0x80

  let[@inline] needs_escape c = c = '"' || c = '\\' || Char.code c < 0x20
  let hex_digits = "0123456789abcdef"

  (* TODO: use [String.for_all] when min OCaml version is >= 4.13 *)
  let[@inline] string_for_all_ f (s : string) : bool =
    try
      for i = 0 to String.length s - 1 do
        let c = String.unsafe_get s i in
        if not (f c) then raise_notrace Exit
      done;
      true
    with Exit -> false
end

(* Emit [s] as a JSON string. *)
let str_val (buf : Buffer.t) (s : string) =
  char buf '"';
  if string_for_all_ (fun c -> not (special_char c)) s then
    (* fast path: plain ASCII *)
    raw_string buf s
  else (
    let i = ref 0 in
    while !i < String.length s do
      let c = String.unsafe_get s !i in
      if Char.code c >= 0x80 then
        i := !i + Utf8_helper.add_char_at buf s !i
      else (
        (match c with
        | '"' -> raw_string buf {|\"|}
        | '\\' -> raw_string buf {|\\|}
        | '\n' -> raw_string buf {|\n|}
        | '\b' -> raw_string buf {|\b|}
        | '\r' -> raw_string buf {|\r|}
        | '\t' -> raw_string buf {|\t|}
        | _ when Char.code c < 0x20 ->
          raw_string buf {|\u00|};
          char buf hex_digits.[Char.code c lsr 4];
          char buf hex_digits.[Char.code c land 0xf]
        | _ -> char buf c);
        incr i
      )
    done
  );
  char buf '"'

(* keys are emitted verbatim, so they must not need escaping *)
let check_key_ (k : string) : unit =
  if
    not
      (string_for_all_ (fun c -> not (needs_escape c)) k
      && Utf8_helper.is_valid_utf_8 k)
  then
    invalid_arg
      (Printf.sprintf "trace-tef: invalid character in argument key %S" k)

(* manual printers for json, to avoid the overhead of printf/bprintf
   (and still avoid a full json dependency) :-).
*)
open struct
  let[@inline] digit buf d = char buf (Char.unsafe_chr (Char.code '0' + d))

  (** Custom decimal writer, to avoid allocating a string *)
  let add_int (buf : Buffer.t) (n : int) : unit =
    if n >= 0 && n < 10 then
      (* fast path: single digit *)
      digit buf n
    else if n = min_int then
      (* [-min_int] overflows *)
      raw_string buf (string_of_int n)
    else (
      let n =
        if n < 0 then (
          char buf '-';
          -n
        ) else
          n
      in
      let p = ref 1 in
      (* written this way to avoid overflow *)
      while !p <= n / 10 do
        p := !p * 10
      done;
      let n = ref n in
      while !p > 0 do
        let d = !n / !p in
        digit buf d;
        n := !n - (d * !p);
        p := !p / 10
      done
    )

  (* print [n] as an unsigned 64-bit hex string ["0x..."], like chrome and
     perfetto do for ids. A string isn't parsed as a double by JSON readers,
     so all 64 bits survive. *)
  let add_hex_id (buf : Buffer.t) (n : int64) : unit =
    raw_string buf {|"0x|};
    (* index of the highest non-zero nibble *)
    let top = ref 15 in
    while
      !top > 0
      && Int64.equal 0L
           (Int64.logand 0xfL (Int64.shift_right_logical n (4 * !top)))
    do
      decr top
    done;
    for i = !top downto 0 do
      let d = Int64.to_int (Int64.shift_right_logical n (4 * i)) land 0xf in
      char buf (String.unsafe_get hex_digits d)
    done;
    char buf '"'

  (* print [ns] nanoseconds as microseconds, keeping sub-µs digits:
     [1500] -> [1.5], [2000] -> [2], [3] -> [0.003]. *)
  let add_us_of_ns (buf : Buffer.t) (ns : int) : unit =
    let ns =
      if ns < 0 then (
        char buf '-';
        -ns
      ) else
        ns
    in
    let us = ns / 1000 in
    add_int buf us;
    let frac = ns - (us * 1000) in
    if frac <> 0 then (
      char buf '.';
      let d1 = frac / 100 in
      digit buf d1;
      let frac = frac - (d1 * 100) in
      if frac <> 0 then (
        let d2 = frac / 10 in
        digit buf d2;
        let d3 = frac - (d2 * 10) in
        if d3 <> 0 then digit buf d3
      )
    )

  (* Shortest of [%.15g] / [%.17g] that reads back as [f] (17 significant
     digits always do). JSON has no nan/infinity, so those become [null]. *)
  let add_float (buf : Buffer.t) (f : float) : unit =
    if Float.is_finite f then (
      let s = Printf.sprintf "%.15g" f in
      let s =
        if Float.equal (float_of_string s) f then
          s
        else
          Printf.sprintf "%.17g" f
      in
      raw_string buf s
    ) else
      raw_string buf "null"

  let add_user_data (buf : Buffer.t) : Trace_core.user_data -> unit = function
    | `None -> raw_string buf "null"
    | `Int i -> add_int buf i
    | `Bool b ->
      raw_string buf
        (if b then
           "true"
         else
           "false")
    | `String s -> str_val buf s
    | `Float f -> add_float buf f

  (* [,"args": {...}], if [args] is not empty *)
  let add_args (buf : Buffer.t) (args : (string * Trace_core.user_data) list) :
      unit =
    if args <> [] then (
      raw_string buf {|,"args":{|};
      List.iteri
        (fun i (k, v) ->
          check_key_ k;
          if i > 0 then char buf ',';
          char buf '"';
          raw_string buf k;
          raw_string buf {|":|};
          add_user_data buf v)
        args;
      char buf '}'
    )
end

let emit_duration_event ~pid ~tid ~name ~start_ns ~end_ns ~args buf : unit =
  raw_string buf {|{"pid":|};
  add_int buf pid;
  raw_string buf {|,"tid":|};
  add_int buf tid;
  raw_string buf {|,"dur":|};
  add_us_of_ns buf (end_ns - start_ns);
  raw_string buf {|,"ts":|};
  add_us_of_ns buf start_ns;
  raw_string buf {|,"name":|};
  str_val buf name;
  raw_string buf {|,"ph":"X"|};
  add_args buf args;
  char buf '}'

(* shared by begin/end async events *)
let emit_async_ ~ph ~pid ~tid ~name ~trace_id ~ts_ns ~args buf : unit =
  raw_string buf {|{"pid":|};
  add_int buf pid;
  raw_string buf {|,"cat":"trace","id":|};
  add_hex_id buf trace_id;
  raw_string buf {|,"tid":|};
  add_int buf tid;
  raw_string buf {|,"ts":|};
  add_us_of_ns buf ts_ns;
  raw_string buf {|,"name":|};
  str_val buf name;
  raw_string buf {|,"ph":"|};
  char buf ph;
  char buf '"';
  add_args buf args;
  char buf '}'

let emit_begin_async ~pid ~tid ~name ~trace_id ~ts_ns ~args buf : unit =
  emit_async_ ~ph:'b' ~pid ~tid ~name ~trace_id ~ts_ns ~args buf

let emit_end_async ~pid ~tid ~name ~trace_id ~ts_ns ~args buf : unit =
  emit_async_ ~ph:'e' ~pid ~tid ~name ~trace_id ~ts_ns ~args buf

let emit_instant_event ~pid ~tid ~name ~ts_ns ~args buf : unit =
  raw_string buf {|{"pid":|};
  add_int buf pid;
  raw_string buf {|,"tid":|};
  add_int buf tid;
  raw_string buf {|,"ts":|};
  add_us_of_ns buf ts_ns;
  raw_string buf {|,"name":|};
  str_val buf name;
  raw_string buf {|,"ph":"I"|};
  add_args buf args;
  char buf '}'

let emit_name_thread ~pid ~tid ~name buf : unit =
  raw_string buf {|{"pid":|};
  add_int buf pid;
  raw_string buf {|,"tid":|};
  add_int buf tid;
  raw_string buf {|,"name":"thread_name","ph":"M"|};
  add_args buf [ "name", `String name ];
  char buf '}'

let emit_process_sort_index ~pid i buf : unit =
  raw_string buf {|{"pid":|};
  add_int buf pid;
  raw_string buf {|,"name":"process_sort_index","ph":"M"|};
  add_args buf [ "sort_index", `Int i ];
  char buf '}'

let emit_thread_sort_index ~pid ~tid i buf : unit =
  raw_string buf {|{"pid":|};
  add_int buf pid;
  raw_string buf {|,"tid":|};
  add_int buf tid;
  raw_string buf {|,"name":"thread_sort_index","ph":"M"|};
  add_args buf [ "sort_index", `Int i ];
  char buf '}'

let emit_name_process ~pid ~name buf : unit =
  raw_string buf {|{"pid":|};
  add_int buf pid;
  raw_string buf {|,"name":"process_name","ph":"M"|};
  add_args buf [ "name", `String name ];
  char buf '}'

let emit_counter ~pid ~tid ~name ~ts_ns buf f : unit =
  raw_string buf {|{"pid":|};
  add_int buf pid;
  raw_string buf {|,"tid":|};
  add_int buf tid;
  raw_string buf {|,"ts":|};
  add_us_of_ns buf ts_ns;
  raw_string buf {|,"name":"c","ph":"C"|};
  add_args buf [ name, `Float f ];
  char buf '}'
