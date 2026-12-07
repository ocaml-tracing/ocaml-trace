(** UTF-8 handling for JSON strings. Full version on OCaml >= 4.14, otherwise
    bytes are passed through unchanged. *)

val add_char_at : Buffer.t -> string -> int -> int
(** [add_char_at buf s i] adds the UTF-8 char starting at [s.[i]] (a byte
    [>= 0x80]), or U+FFFD if it's ill-formed. Returns the number of bytes
    consumed. *)

val is_valid_utf_8 : string -> bool
