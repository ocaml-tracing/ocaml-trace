open Common_

type t = {
  on_json: Buffer.t -> unit;
  flush: unit -> unit;
  close: unit -> unit;
}

open struct
  let with_lock lock f =
    Mutex.lock lock;
    try
      let res = f () in
      Mutex.unlock lock;
      res
    with e ->
      let bt = Printexc.get_raw_backtrace () in
      Mutex.unlock lock;
      Printexc.raise_with_backtrace e bt

  let[@inline] catch_sys_error f = try f () with Sys_error _ -> ()
end

let of_out_channel ~close_channel ~jsonl oc : t =
  let lock = Mutex.create () in
  let first = ref true in
  let closed = ref false in
  (* events arriving after [close] (e.g. spans exited concurrently with
     shutdown) are dropped, and I/O errors never escape into user code *)
  let flush () =
    let@ () = with_lock lock in
    if not !closed then (
      try flush oc with Sys_error _ -> ()
    )
  in
  let close () =
    let@ () = with_lock lock in
    if not !closed then (
      closed := true;
      (let@ () = catch_sys_error in
       if not jsonl then (
         (* an empty trace must still be a valid JSON array *)
         if !first then output_char oc '[';
         output_char oc ']'
       );
       Stdlib.flush oc);
      if close_channel then close_out_noerr oc
    )
  in
  let on_json buf =
    let@ () = with_lock lock in
    if not !closed then (
      let@ () = catch_sys_error in
      if not jsonl then
        if !first then (
          output_char oc '[';
          first := false
        ) else
          output_string oc ",\n";
      Buffer.output_buffer oc buf;
      if jsonl then output_char oc '\n'
    )
  in
  { flush; close; on_json }

let of_buffer ~jsonl (buf : Buffer.t) : t =
  let lock = Mutex.create () in
  let first = ref true in
  let closed = ref false in
  let close () =
    let@ () = with_lock lock in
    if not !closed then (
      closed := true;
      if not jsonl then (
        if !first then Buffer.add_char buf '[';
        Buffer.add_char buf ']'
      )
    )
  in
  let on_json json =
    let@ () = with_lock lock in
    if not !closed then (
      if not jsonl then
        if !first then (
          Buffer.add_char buf '[';
          first := false
        ) else
          Buffer.add_string buf ",\n";
      Buffer.add_buffer buf json;
      if jsonl then Buffer.add_char buf '\n'
    )
  in
  { flush = ignore; close; on_json }
