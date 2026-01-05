module Aoc = Advent_of_code_2025.Aoc

module Interval : sig

  type t = private int * int

  val hi : t -> int

  val lo : t -> int

  val make : int -> int -> t

  val merge : t Seq.t -> t Seq.t

  val of_tuple : int * int -> t

  val parse : string -> t

  val show : t -> string

  val to_tuple : t -> int * int

end = struct

  type t = int * int

  let hi (_, x) = x

  let lo (x, _) = x

  type merge_result = | One of t | Two of t * t

  let make i1 i2 =
    if i1 <= i2 then (i1, i2)
    else invalid_arg @@ Printf.sprintf "bad input: %d %d" i1 i2

  let merge ints =

    let merge' : t -> t -> merge_result = fun i1 i2 ->
      match i1, i2 with
      | (a1, a2), (b1, b2) when b1 >= a1 && b1 <= a2 -> One (a1, max a2 b2)
      | (a1, a2), (b1, b2) when a1 >= b1 && a1 <= b2 -> One (b1, max a2 b2)
      | _ -> Two (i1, i2)
    in

    let rec helper : t Seq.t -> t Seq.t = fun s ->
      match s () with
      | Seq.Nil -> s
      | Seq.Cons (i1, s2) ->
          (match s2 () with
          | Seq.Nil -> s
          | Seq.Cons (i2, s3) ->
              (match merge' i1 i2 with
              | One x -> helper (fun () -> Seq.Cons (x, s3))
              | Two (x, _) -> fun () -> Seq.Cons (x, helper s2)))
    in

    helper ints

  let of_tuple (a, b) = make a b

  let parse s =
    match String.split_on_char '-' s with
    | first :: last :: [] -> make (int_of_string first) (int_of_string last)
    | _ -> failwith (Printf.sprintf "bad input: %s" s)

  let show (a, b) =
    Printf.sprintf "%d-%d" a b

  let to_tuple (a, b) = (a, b)

end

let seq_max : int Seq.t -> int = fun s ->
  Seq.fold_left Int.max (Seq.uncons s |> Option.get |> function | (a, _) -> a) (Seq.drop 1 s)

let parse_input : string -> Interval.t list = fun s ->
  let module S = String in
  S.split_on_char ',' s
  |> List.map Interval.parse

(* Assumes sorted by first value *)
let rec merge_intervals = function
  | [] -> []
  | x :: [] -> [x]
  | (a1, b1) :: (a2, b2) :: rest when a2 <= b1 ->
      merge_intervals @@ (a1, max b1 b2) :: rest
  | x :: y :: rest -> x :: merge_intervals (y :: rest)

let chunk_string (i : int) (s : string) : string Seq.t =
  let f = function
    | "" -> None
    | s' when String.length s' <= i -> Some (s', "")
    | s' -> Some (String.sub s' 0 i, String.sub s' i (String.length s' - i))
  in
  Seq.unfold f s

let rec fold_right f seq ~init =
  match seq () with
  | Seq.Nil -> init
  | Seq.Cons (x, seq') -> f x (fold_right f seq' ~init:init)


let group : 'a Seq.t -> 'a Seq.t Seq.t = fun s ->
  let f (x : 'a) (ss : 'a Seq.t Seq.t) =
    match ss () with
    | Seq.Nil -> Seq.return (Seq.return x)
    | Seq.Cons (s, ss') ->
        (match s () with
        | Seq.Nil -> assert false
        | Seq.Cons (x', _) ->
            if x = x'
            then Seq.cons (Seq.cons x s) ss'
            else Seq.cons (Seq.return x) ss)
  in

  match s () with
  | Seq.Nil -> Seq.empty
  | Seq.Cons _ -> fold_right f s ~init:Seq.empty

let list_max: int list -> int = function
  | [] -> failwith "empty list"
  | i :: rest -> List.fold_left (fun acc m -> max acc m) i rest

let repeat_count n =
  let repeat_count': string Seq.t -> int = fun s ->
    group s |> Seq.fold_left (fun a x -> max a (Seq.length x)) 0
  in

  let s = Int.to_string n in
  Seq.ints 1
  |> Seq.take_while ((<=) (String.length s / 2))
  |> Seq.map (fun i ->
      chunk_string i s
      |> repeat_count')
  |> seq_max

let () =
  let input =
    Aoc.stdin_lines ()
    |> Seq.map (fun s -> String.split_on_char ',' s |> List.map Interval.parse)
    |> Seq.uncons
    |> Option.get
    |> (function | (a, _) -> a)
    |> List.sort (fun i1 i2 -> Int.compare (Interval.lo i1) (Interval.lo i2))
    |> List.to_seq
    |> Interval.merge
  in

  let x =
    input
    |> Seq.map (fun i ->
                Seq.ints (Interval.lo i)
                |> Seq.take_while ((<=) (Interval.hi i))
                |> Seq.map repeat_count |> seq_max)
    |> Seq.filter ((=) 2)
    |> Seq.length
  in

  print_endline @@ string_of_int x;

  let input' = "123456789" |> chunk_string 2 |> List.of_seq in
  Printf.printf "[%s]\n" (String.concat "; " input');


  let test = [1; 1; 1; 2; 2; 3; 4; 5; 5] |> List.to_seq in
  print_endline @@ [%show: int list list] (group test |> Seq.map List.of_seq |> List.of_seq);

  let test = "Mississippi" |> String.to_seq in
  print_endline @@ [%show: char list list] (group test |> Seq.map List.of_seq |> List.of_seq);

  let test = Seq.empty in
  print_endline @@ [%show: char list list] (group test |> Seq.map List.of_seq |> List.of_seq);

  let test = Seq.return 42 in
  print_endline @@ [%show: int list list] (group test |> Seq.map List.of_seq |> List.of_seq);
