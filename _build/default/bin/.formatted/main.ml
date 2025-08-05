let run cmd =
  let inp = Unix.open_process_in cmd in
  let r = In_channel.input_all inp in
  In_channel.close inp;
  r

let is_removeable c =
  (* Unicode '├', '─', '│','└' *)
  List.mem c
    [
      Uchar.of_int 0x2500;
      Uchar.of_int 0x2502;
      Uchar.of_int 0x251C;
      Uchar.of_int 0x2514;
    ]

let clean_string str =
  let buffer = Buffer.create 16 in
  let len = String.length str in
  let rec loop i =
    if i < len then (
      let d = String.get_utf_8_uchar str i in
      let char_length = Uchar.utf_decode_length d in
      let uc = Uchar.utf_decode_uchar d in
      if not (is_removeable uc) then Buffer.add_utf_8_uchar buffer uc;
      loop (i + char_length))
  in
  loop 0;
  Buffer.contents buffer

let () =
  let wpctl_output = run "wpctl status" in
  let cleaned = clean_string wpctl_output in
  Printf.printf "Original %s\nCleaned: %s\n" wpctl_output cleaned
