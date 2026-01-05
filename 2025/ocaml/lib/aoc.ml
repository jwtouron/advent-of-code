let stdin_lines () =
  let open In_channel in
  Seq.unfold (function
    | None -> None
    | Some line -> Some (line, input_line stdin)) (input_line stdin)
