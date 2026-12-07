(* UTF-8 handling in TEF strings (needs OCaml >= 4.14) *)

let () =
  let show s =
    let b = Buffer.create 16 in
    Trace_tef.Writer.emit_instant_event ~pid:1 ~tid:1 ~name:s ~ts_ns:0 ~args:[]
      b;
    print_endline (Buffer.contents b)
  in
  show "caf\xc3\xa9 \xe2\x82\xac \xf0\x9f\x98\x80";
  (* invalid: lone continuation, truncated, overlong, surrogate, > U+10FFFF *)
  show "a\x80b";
  show "trunc\xe2\x82";
  show "over\xc0\xaf";
  show "surr\xed\xa0\x80";
  show "big\xf4\x90\x80\x80";
  (* utf8 key is fine *)
  let b = Buffer.create 16 in
  Trace_tef.Writer.emit_instant_event ~pid:1 ~tid:1 ~name:"x" ~ts_ns:0
    ~args:[ "cl\xc3\xa9", `Int 1 ]
    b;
  print_endline (Buffer.contents b);
  (* invalid utf8 key is rejected *)
  try
    Trace_tef.Writer.emit_instant_event ~pid:1 ~tid:1 ~name:"x" ~ts_ns:0
      ~args:[ "a\xffb", `Int 1 ]
      (Buffer.create 16)
  with Invalid_argument _ -> print_endline "invalid_arg"
