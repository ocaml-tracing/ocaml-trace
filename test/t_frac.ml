let ( let@ ) = ( @@ )

(* timestamps that are not whole microseconds keep their sub-µs digits *)

module Trace = Trace_core

let () =
  Trace_tef.Private_.mock_all_ ();
  (* each clock read returns the next value, in nanoseconds *)
  let times =
    ref [ 1_500; 2_750; 3_005; 3_305; 10_000; 12_345; 20_010; 20_030 ]
  in
  (Trace_util.Mock_.Inner.get_now_ns_ref :=
     fun () ->
       match !times with
       | [] -> assert false
       | t :: tl ->
         times := tl;
         Int64.of_int t);
  let@ () = Trace_tef.with_setup ~out:`Stdout () in
  (* ts 1.5, dur 1.25 *)
  Trace.with_span ~__FILE__ ~__LINE__ "a" (fun _ -> ());
  (* ts 3.005, dur 0.3 *)
  Trace.with_span ~__FILE__ ~__LINE__ "b" (fun _ -> ());
  (* ts 10 *)
  Trace.message "m";
  (* ts 12.345 *)
  Trace.counter_float "c" 1.;
  (* ts 20.01, dur 0.02 *)
  Trace.with_span ~__FILE__ ~__LINE__ "d" (fun _ -> ())
