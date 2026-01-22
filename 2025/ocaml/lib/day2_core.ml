let chunk_string (i : int) (s : string) : string Seq.t =
  let f = function
    | "" -> None
    | s' when String.length s' <= i -> Some (s', "")
    | s' -> Some (String.sub s' 0 i, String.sub s' i (String.length s' - i))
  in
  Seq.unfold f s

let repeat_count : int -> int = fun n ->
  let repeat_count': string Seq.t -> int = fun s ->
    let x = Seq_utils.group in
    Seq_utils.group s
    |> Seq_utils.min ~key:Seq.length
    |>  Option.get |> Seq.length
  in

  let s = Int.to_string n in
  Seq.ints 1
  |> Seq.take_while (fun i -> i <= (String.length s / 2))
  |> Seq.map (fun i ->
      chunk_string i s
      |> repeat_count')
  |> fun s' ->
      match Seq_utils.max s' with
      | Some x -> x
      | None -> failwith (Printf.sprintf "repeat_count, seq_max: %d\n" n)
