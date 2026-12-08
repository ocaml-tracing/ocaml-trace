(* Safety net for the hand-written TEF writer: emit random events, re-parse
   them with jsonm, and check we get back the same data. *)

module W = Trace_tef.Writer

type json =
  | Null
  | Bool of bool
  | Float of float
  | String of string
  | Arr of json list
  | Obj of (string * json) list

(* parse exactly one JSON value from [s] *)
let parse (s : string) : json =
  let d = Jsonm.decoder ~encoding:`UTF_8 (`String s) in
  let fail e =
    Format.kasprintf failwith "jsonm: %a@ in %S" Jsonm.pp_error e s
  in
  let next () =
    match Jsonm.decode d with
    | `Lexeme l -> l
    | `Error e -> fail e
    | `End | `Await -> failwith ("unexpected end of input in " ^ s)
  in
  let rec value = function
    | `Null -> Null
    | `Bool b -> Bool b
    | `Float f -> Float f
    | `String s -> String s
    | `As -> arr []
    | `Os -> obj []
    | `Name _ | `Ae | `Oe -> failwith ("unexpected lexeme in " ^ s)
  and arr acc =
    match next () with
    | `Ae -> Arr (List.rev acc)
    | l -> arr (value l :: acc)
  and obj acc =
    match next () with
    | `Oe -> Obj (List.rev acc)
    | `Name k -> obj ((k, value (next ())) :: acc)
    | _ -> failwith ("expected a key in " ^ s)
  in
  let v = value (next ()) in
  (match Jsonm.decode d with
  | `End -> ()
  | `Error e -> fail e
  | _ -> failwith ("trailing data in " ^ s));
  v

(* compare objects regardless of field order, rejecting duplicate keys *)
let rec normalize = function
  | Obj l ->
    let l = List.sort (fun (a, _) (b, _) -> compare a b) l in
    let rec check_dups = function
      | (a, _) :: ((b, _) :: _ as tl) ->
        if a = b then failwith ("duplicate key " ^ a);
        check_dups tl
      | _ -> ()
    in
    check_dups l;
    Obj (List.map (fun (k, v) -> k, normalize v) l)
  | Arr l -> Arr (List.map normalize l)
  | j -> j

let rec pp out = function
  | Null -> Format.fprintf out "null"
  | Bool b -> Format.fprintf out "%b" b
  | Float f -> Format.fprintf out "%h" f
  | String s -> Format.fprintf out "%S" s
  | Arr l ->
    Format.fprintf out "[%a]"
      (Format.pp_print_list ~pp_sep:(fun out () -> Format.fprintf out ",") pp)
      l
  | Obj l ->
    Format.fprintf out "{%a}"
      (Format.pp_print_list
         ~pp_sep:(fun out () -> Format.fprintf out ",")
         (fun out (k, v) -> Format.fprintf out "%S:%a" k pp v))
      l

(** {2 Random inputs} *)

(* jsonm reads numbers as floats, so stay where they are exact *)
let max_exact = (1 lsl 53) - 1

let rand_int () : int =
  match Random.int 4 with
  | 0 -> List.nth [ 0; 1; 9; 10; -1; -10; max_exact; -max_exact ] (Random.int 8)
  | 1 -> Random.int 100
  | _ ->
    let n = Random.full_int max_exact in
    if Random.bool () then
      n
    else
      -n

let rand_nat () = abs (rand_int ())

let rand_uchar () : Uchar.t =
  let rec loop () =
    let n =
      if Random.bool () then
        0x80 + Random.int 0x780 (* 2 bytes *)
      else
        Random.int 0x110000
    in
    if Uchar.is_valid n then
      Uchar.of_int n
    else
      loop ()
  in
  loop ()

(* valid UTF-8, with plenty of chars that need escaping *)
let rand_string () : string =
  let b = Buffer.create 16 in
  for _ = 1 to Random.int 20 do
    match Random.int 6 with
    | 0 | 1 -> Buffer.add_char b (Char.chr (0x20 + Random.int 95))
    | 2 -> Buffer.add_char b "\"\\\n\t\b\r\000\031\127/".[Random.int 10]
    | 3 -> Buffer.add_char b (Char.chr (Random.int 0x20))
    | _ -> Buffer.add_utf_8_uchar b (rand_uchar ())
  done;
  Buffer.contents b

(* keys are not escaped by the writer, so only generate keys that need no
   escaping *)
let rand_key i : string =
  let b = Buffer.create 8 in
  for _ = 0 to Random.int 6 do
    match Random.int 4 with
    | 0 -> Buffer.add_utf_8_uchar b (rand_uchar ())
    | _ ->
      let c = Char.chr (0x20 + Random.int 95) in
      if c <> '"' && c <> '\\' then Buffer.add_char b c
  done;
  (* make keys unique *)
  Printf.sprintf "%s%d" (Buffer.contents b) i

(* what the writer prints for floats, as read back *)
let float_as_printed f =
  if Float.is_finite f then
    Float f
  else
    Null

let special_floats =
  [|
    nan;
    infinity;
    neg_infinity;
    0.;
    -0.;
    max_float;
    -.max_float;
    min_float;
    epsilon_float;
    5e-324 (* smallest subnormal *);
    0.1;
    1. /. 3.;
  |]

let rand_float () : float =
  match Random.int 5 with
  | 0 -> float (rand_int ())
  | 1 -> Random.float 1.
  | 2 -> Random.float 1e30 -. 5e29
  | 3 -> special_floats.(Random.int (Array.length special_floats))
  | _ -> Int64.float_of_bits (Random.bits64 ())

let rand_args () : (string * Trace_core.user_data) list * json =
  let l =
    List.init (Random.int 4) (fun i ->
        let k = rand_key i in
        match Random.int 5 with
        | 0 -> k, `None, Null
        | 1 ->
          let b = Random.bool () in
          k, `Bool b, Bool b
        | 2 ->
          let n = rand_int () in
          k, `Int n, Float (float n)
        | 3 ->
          let s = rand_string () in
          k, `String s, String s
        | _ ->
          let f = rand_float () in
          k, `Float f, float_as_printed f)
  in
  List.map (fun (k, v, _) -> k, v) l, Obj (List.map (fun (k, _, j) -> k, j) l)

(* microseconds, as read back from the printed nanoseconds *)
let us ns = Float (float ns /. 1000.)

let with_args fields (args, jargs) =
  if args = [] then
    fields
  else
    fields @ [ "args", jargs ]

(** {2 Events} *)

(* a random event, emitted with the writer, and the JSON we expect back *)
let rand_event (buf : Buffer.t) : json =
  let pid = rand_int () and tid = rand_int () and name = rand_string () in
  let num n = Float (float n) in
  match Random.int 9 with
  | 0 ->
    let start_ns = rand_nat () and dur_ns = rand_nat () in
    let end_ns = start_ns + dur_ns in
    let ((args, _) as a) = rand_args () in
    W.emit_duration_event ~pid ~tid ~name ~start_ns ~end_ns ~args buf;
    Obj
      (with_args
         [
           "pid", num pid;
           "tid", num tid;
           "dur", us (end_ns - start_ns);
           "ts", us start_ns;
           "name", String name;
           "ph", String "X";
         ]
         a)
  | (1 | 2) as k ->
    (* any 64 bits, including "negative" ones and small ones *)
    let trace_id =
      match Random.int 3 with
      | 0 -> Int64.of_int (Random.int 20)
      | _ ->
        Random.int64 Int64.max_int |> Int64.add (Random.int64 Int64.max_int)
    and ts_ns = rand_nat () in
    let ((args, _) as a) = rand_args () in
    if k = 1 then
      W.emit_begin_async ~pid ~tid ~name ~trace_id ~ts_ns ~args buf
    else
      W.emit_end_async ~pid ~tid ~name ~trace_id ~ts_ns ~args buf;
    Obj
      (with_args
         [
           "pid", num pid;
           "cat", String "trace";
           "id", String (Printf.sprintf "0x%Lx" trace_id);
           "tid", num tid;
           "ts", us ts_ns;
           "name", String name;
           ( "ph",
             String
               (if k = 1 then
                  "b"
                else
                  "e") );
         ]
         a)
  | 3 ->
    let ts_ns = rand_nat () in
    let ((args, _) as a) = rand_args () in
    W.emit_instant_event ~pid ~tid ~name ~ts_ns ~args buf;
    Obj
      (with_args
         [
           "pid", num pid;
           "tid", num tid;
           "ts", us ts_ns;
           "name", String name;
           "ph", String "I";
         ]
         a)
  | 4 ->
    W.emit_name_thread ~pid ~tid ~name buf;
    Obj
      [
        "pid", num pid;
        "tid", num tid;
        "name", String "thread_name";
        "ph", String "M";
        "args", Obj [ "name", String name ];
      ]
  | 5 ->
    W.emit_name_process ~pid ~name buf;
    Obj
      [
        "pid", num pid;
        "name", String "process_name";
        "ph", String "M";
        "args", Obj [ "name", String name ];
      ]
  | 6 ->
    let i = rand_int () in
    W.emit_process_sort_index ~pid i buf;
    Obj
      [
        "pid", num pid;
        "name", String "process_sort_index";
        "ph", String "M";
        "args", Obj [ "sort_index", num i ];
      ]
  | 7 ->
    let i = rand_int () in
    W.emit_thread_sort_index ~pid ~tid i buf;
    Obj
      [
        "pid", num pid;
        "tid", num tid;
        "name", String "thread_sort_index";
        "ph", String "M";
        "args", Obj [ "sort_index", num i ];
      ]
  | _ ->
    let ts_ns = rand_nat () and f = rand_float () in
    let key = rand_key 0 in
    W.emit_counter ~pid ~tid ~name:key ~ts_ns buf f;
    Obj
      [
        "pid", num pid;
        "tid", num tid;
        "ts", us ts_ns;
        "name", String "c";
        "ph", String "C";
        "args", Obj [ key, float_as_printed f ];
      ]

let n_events = 20_000

let () =
  Random.init 42;
  let buf = Buffer.create 256 in
  for _ = 1 to n_events do
    Buffer.clear buf;
    let expected = rand_event buf in
    let json = Buffer.contents buf in
    let got = parse json in
    if normalize got <> normalize expected then
      Format.kasprintf failwith "mismatch for %S:@ got %a@ expected %a" json pp
        got pp expected
  done;
  Printf.printf "%d random events round-trip through jsonm\n" n_events

(* invalid UTF-8 must still produce valid JSON (jsonm rejects malformed
   UTF-8) *)
let () =
  let buf = Buffer.create 256 in
  for _ = 1 to n_events do
    Buffer.clear buf;
    let name =
      String.init (Random.int 12) (fun _ -> Char.chr (Random.int 256))
    in
    W.emit_instant_event ~pid:1 ~tid:1 ~name ~ts_ns:0 ~args:[] buf;
    match parse (Buffer.contents buf) with
    | Obj _ -> ()
    | _ -> failwith "expected an object"
  done;
  Printf.printf "%d events with random bytes parse as JSON\n" n_events
