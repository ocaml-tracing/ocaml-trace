open struct
  module A = Trace_core.Internal_.Atomic_
end

type t = int64

module Gen : sig
  type t

  val create : unit -> t
  val gen : t -> int64
end = struct
  type t = {
    base: int64 option A.t;
        (** random start, picked on the first [gen] (not in [create]), so that
            processes forked after [create] still pick different ones *)
    n: int A.t;
  }

  let create () = { base = A.make None; n = A.make 0 }

  (* Ids from different processes can end up in the same trace (e.g. with
     tldrs), so they must not all start at 0. Writers must treat ids as
     unsigned 64-bit: [gen] may wrap around. *)
  let[@inline never] init_base (self : t) : int64 =
    let b =
      if !Mock_.Inner.mock then
        0L
      else (
        let st = Random.State.make_self_init () in
        Random.State.int64 st Int64.max_int
      )
    in
    (* if another domain won the race, use its base *)
    ignore (A.compare_and_set self.base None (Some b) : bool);
    Option.get (A.get self.base)

  let[@inline] gen (self : t) : int64 =
    let base =
      match A.get self.base with
      | Some b -> b
      | None -> init_base self
    in
    Int64.add base (Int64.of_int (A.fetch_and_add self.n 1))
end
