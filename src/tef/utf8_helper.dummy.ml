let add_char_at buf s i : int =
  Buffer.add_char buf (String.unsafe_get s i);
  1

let is_valid_utf_8 _ = true
