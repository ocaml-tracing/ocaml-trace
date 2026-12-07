(* regression tests for the TEF exporter *)
module E = Trace_tef.Exporter

let event () =
  let b = Buffer.create 16 in
  Buffer.add_string b {|{"a":1}|};
  b

let () =
  (* empty trace is still a valid JSON array *)
  let out = Buffer.create 16 in
  let e = E.of_buffer ~jsonl:false out in
  e.close ();
  print_endline (Buffer.contents out);

  (* events after close are dropped *)
  let out = Buffer.create 16 in
  let e = E.of_buffer ~jsonl:false out in
  e.on_json (event ());
  e.close ();
  e.on_json (event ());
  e.close ();
  print_endline (Buffer.contents out);

  (* writing to a closed channel does not raise *)
  let file = Filename.temp_file "trace_exporter" ".json" in
  let oc = open_out file in
  let e = E.of_out_channel ~close_channel:true ~jsonl:false oc in
  e.on_json (event ());
  e.close ();
  e.on_json (event ());
  e.flush ();
  let ic = open_in file in
  print_endline (input_line ic);
  close_in ic;
  Sys.remove file;

  (* keys that need escaping are rejected *)
  let b = Buffer.create 16 in
  try
    Trace_tef.Writer.emit_instant_event ~pid:1 ~tid:1 ~name:"x" ~ts_ns:0
      ~args:[ "bad\"key", `Int 1 ]
      b
  with Invalid_argument _ -> print_endline "invalid_arg"

let () =
  (* string escaping *)
  let show s =
    let b = Buffer.create 16 in
    Trace_tef.Writer.emit_instant_event ~pid:1 ~tid:1 ~name:s ~ts_ns:0 ~args:[]
      b;
    print_endline (Buffer.contents b)
  in
  show "plain";
  show "q\"b\\n\n\t\001"
