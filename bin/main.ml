(* A sink type represent an sudio sink from the wpctl command *)
type sink = { name : string; selected : bool; id : int }

let run_command cmd =
  (* Run a shell command in the current environment - if 
     the result is a non zero exit code just exit with code 0*)
  let env = Unix.environment () in
  let ((stdout_in_chan, _stdin_out_chan, _stderr_in_chan) as process) =
    Unix.open_process_full cmd env
  in
  let stdout_output = In_channel.input_all stdout_in_chan in
  let result = Unix.close_process_full process in
  match result with
  | Unix.WEXITED 0 -> String.trim stdout_output
  | WEXITED d | WSIGNALED d | WSTOPPED d ->
      Printf.printf "Process exited: %d" d;
      exit 0

let removable_characters =
  (* wpctl output contains unicode characters that we want
     to remove.

     Unicode (├, 251C), (─, 2500), (│, 2502),(└,2514) *)
  [
    Uchar.of_int 0x2500;
    Uchar.of_int 0x2502;
    Uchar.of_int 0x251C;
    Uchar.of_int 0x2514;
  ]

let is_removeable c =
  (* A removeable in this case is a unicode character that should
     be removed to allow for easier handling. *)
  List.mem c removable_characters

let string_to_lines str = String.split_on_char '\n' str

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
  List.map
    (fun line -> String.trim line)
    (string_to_lines (Buffer.contents buffer))

let sinks lines =
  let is_sinks_section line =
    let trimmed = String.trim line in
    Str.string_match (Str.regexp "Sinks:") trimmed 0
  in
  let is_empty_line line =
    let trimmed = String.trim line in
    trimmed = ""
  in
  let rec aux in_sinks acc = function
    | [] -> acc
    | line :: t -> (
        match in_sinks with
        | true ->
            if is_empty_line line then aux false acc t
            else aux true (line :: acc) t
        | false ->
            if is_sinks_section line then aux true acc t else aux in_sinks acc t
        )
  in
  List.rev (aux false [] lines)

let format_sink_representaion sinks =
  let rec aux acc = function
    | [] -> acc
    | sink :: t ->
        let sink = Str.split (Str.regexp "\\[vol:") sink in
        let without_vol = List.nth sink 0 in
        aux (without_vol :: acc) t
  in
  aux [] sinks

let selected_sink_name sink =
  let without_asterisk = Str.global_replace (Str.regexp "\\*") "" sink in
  let trimmed = String.trim without_asterisk in
  trimmed ^ " - Default"

let strip_selected_sink sinks =
  let rec aux acc = function
    | [] -> acc
    | sink :: t ->
        let selected_sink = Str.string_match (Str.regexp "\\*") sink 0 in
        if selected_sink then aux (selected_sink_name sink :: acc) t
        else aux (sink :: acc) t
  in
  aux [] sinks

let sinks_to_sink_records sinks =
  let rec aux acc = function
    | [] -> acc
    | sink :: t ->
        let splitted = String.split_on_char '.' sink in
        let id = String.trim (List.nth splitted 0) in
        let sink_name = String.trim (List.nth splitted 1) in
        let is_selected = String.ends_with ~suffix:"Default" sink in
        let sink_record =
          { name = sink_name; selected = is_selected; id = int_of_string id }
        in
        aux (sink_record :: acc) t
  in
  aux [] sinks

let sinks_to_wofi_options sinks =
  let rec aux acc = function
    | [] -> acc
    | sink :: t ->
        let option =
          if sink.selected then Printf.sprintf "<b>-> %s</b>\n" sink.name
          else Printf.sprintf "%s\n" sink.name
        in
        aux (option ^ acc) t
  in
  aux "" sinks

let () =
  (* Basically - run wpctl status, get the sinks available, do some str formatting
     to present the sinks, pick one using wofi and use the selected one with
     wpctl set-default ID *)
  let wpctl_output = run_command "wpctl status" in
  let cleaned_lines = clean_string wpctl_output in
  let all_sinks = sinks cleaned_lines in
  let formatted_sinks = format_sink_representaion all_sinks in
  let with_selected = strip_selected_sink formatted_sinks in
  let records = sinks_to_sink_records with_selected in
  let sorted_options =
    List.sort (fun a b -> compare a.selected b.selected) records
  in
  let options = sinks_to_wofi_options sorted_options in
  let selected_sink_name =
    run_command
      (Printf.sprintf
         "echo '%s' | wofi --show=dmenu --hide-scroll --allow-markup \
          --define=hide_search=true --location=top_right --width=600 \
          --height=200 --xoffset=-60"
         options)
  in
  let selected_sink =
    List.find_opt (fun sink -> sink.name = selected_sink_name) records
  in
  match selected_sink with
  | Some sink ->
      let _ = run_command (Printf.sprintf "wpctl set-default %d" sink.id) in
      ()
  | None -> exit 0
