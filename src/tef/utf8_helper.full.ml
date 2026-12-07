let add_char_at buf s i : int =
  let d = String.get_utf_8_uchar s i in
  let len = Uchar.utf_decode_length d in
  if Uchar.utf_decode_is_valid d then
    Buffer.add_substring buf s i len
  else
    Buffer.add_utf_8_uchar buf Uchar.rep;
  len

let is_valid_utf_8 = String.is_valid_utf_8
