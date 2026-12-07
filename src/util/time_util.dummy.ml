let[@inline] get_time_ns () : int64 = Int64.of_float (Sys.time () *. 1e9)
