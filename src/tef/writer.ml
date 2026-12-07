let char = Buffer.add_char
let raw_string = Buffer.add_string

open struct
  (* does this byte need escaping (or utf8 handling)? *)
  let[@inline] special_char c =
    c = '"' || c = '\\' || Char.code c < 0x20 || Char.code c >= 0x80

  let[@inline] needs_escape c = c = '"' || c = '\\' || Char.code c < 0x20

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
          Printf.bprintf buf {|\u%04x|} (Char.code c)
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

let pp_user_data_ (out : Buffer.t) : Trace_core.user_data -> unit = function
  | `None -> raw_string out "null"
  | `Int i -> Printf.bprintf out "%d" i
  | `Bool b -> Printf.bprintf out "%b" b
  | `String s -> str_val out s
  | `Float f -> Printf.bprintf out "%g" f

(* emit args, if not empty. [ppv] is used to print values. *)
let emit_args_o_ ppv (out : Buffer.t) args : unit =
  if args <> [] then (
    Printf.bprintf out {json|,"args": {|json};
    List.iteri
      (fun i (n, value) ->
        check_key_ n;
        if i > 0 then raw_string out ",";
        Printf.bprintf out {json|"%s":%a|json} n ppv value)
      args;
    char out '}'
  )

open struct
  let[@inline] digit buf d = char buf (Char.unsafe_chr (Char.code '0' + d))

  (* print [ns] nanoseconds as microseconds, keeping sub-µs digits:
     [1500] -> [1.5], [2000] -> [2], [3] -> [0.003]. *)
  let us_of_ns (buf : Buffer.t) (ns : int) : unit =
    let ns =
      if ns < 0 then (
        char buf '-';
        -ns
      ) else
        ns
    in
    let us = ns / 1000 in
    Buffer.add_string buf (string_of_int us);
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
end

let emit_duration_event ~pid ~tid ~name ~start_ns ~end_ns ~args buf : unit =
  let dur = end_ns - start_ns in
  let ts = start_ns in

  Printf.bprintf buf
    {json|{"pid":%d,"cat":"","tid": %d,"dur": %a,"ts": %a,"name":%a,"ph":"X"%a}|json}
    pid tid us_of_ns dur us_of_ns ts str_val name
    (emit_args_o_ pp_user_data_)
    args

let emit_begin_async ~pid ~tid ~name ~trace_id ~ts_ns ~args buf =
  Printf.bprintf buf
    {json|{"pid":%d,"cat":"trace","id":%Ld,"tid": %d,"ts": %a,"name":%a,"ph":"%c"%a}|json}
    pid trace_id tid us_of_ns ts_ns str_val name 'b'
    (emit_args_o_ pp_user_data_)
    args

let emit_end_async ~pid ~tid ~name ~(trace_id : int64) ~ts_ns ~args buf : unit =
  Printf.bprintf buf
    {json|{"pid":%d,"cat":"trace","id":%Ld,"tid": %d,"ts": %a,"name":%a,"ph":"%c"%a}|json}
    pid trace_id tid us_of_ns ts_ns str_val name 'e'
    (emit_args_o_ pp_user_data_)
    args

let emit_instant_event ~pid ~tid ~name ~ts_ns ~args buf : unit =
  Printf.bprintf buf
    {json|{"pid":%d,"cat":"","tid": %d,"ts": %a,"name":%a,"ph":"I"%a}|json} pid
    tid us_of_ns ts_ns str_val name
    (emit_args_o_ pp_user_data_)
    args

let emit_name_thread ~pid ~tid ~name buf : unit =
  Printf.bprintf buf
    {json|{"pid":%d,"tid": %d,"name":"thread_name","ph":"M"%a}|json} pid tid
    (emit_args_o_ pp_user_data_)
    [ "name", `String name ]

let emit_process_sort_index ~pid i buf : unit =
  Printf.bprintf buf
    {json|{"pid":%d,"name":"process_sort_index","ph":"M"%a}|json} pid
    (emit_args_o_ pp_user_data_)
    [ "sort_index", `Int i ]

let emit_thread_sort_index ~pid ~tid i buf : unit =
  Printf.bprintf buf
    {json|{"pid":%d,"tid": %d,"name":"thread_sort_index","ph":"M"%a}|json} pid
    tid
    (emit_args_o_ pp_user_data_)
    [ "sort_index", `Int i ]

let emit_name_process ~pid ~name buf : unit =
  Printf.bprintf buf {json|{"pid":%d,"name":"process_name","ph":"M"%a}|json} pid
    (emit_args_o_ pp_user_data_)
    [ "name", `String name ]

let emit_counter ~pid ~tid ~name ~ts_ns buf f : unit =
  Printf.bprintf buf
    {json|{"pid":%d,"tid":%d,"ts":%a,"name":"c","ph":"C"%a}|json} pid tid
    us_of_ns ts_ns
    (emit_args_o_ pp_user_data_)
    [ name, `Float f ]
