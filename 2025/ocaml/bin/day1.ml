let string_tail s i = String.sub s i (String.length s - i)

module Rotation = struct
  exception BadInput of string

  type t = L of int | R of int

  let parse (s : string) : t =
    let open String in
    if length s < 2 then raise (BadInput s);
    let dir = get s 0 in
    let amount = int_of_string (sub s 1 (length s - 1)) in
    match dir with
    | 'R' -> R amount
    | 'L' -> L amount
    | _ -> raise (BadInput s)

  let show = function
    | L x -> "L" ^ string_of_int x
    | R x -> "R" ^ string_of_int x

  let rotate p = function
    | R x -> (p + x) mod 100
    | L x -> (((p - x) mod 100) + 100) mod 100

  let amt = function R x -> x | L x -> x
end

let fold_stdin_lines (f : 'acc -> string -> 'acc) (init : 'acc) : 'acc =
  In_channel.fold_lines f init In_channel.stdin

let print_answer ?(eq = (=)) ~pp (label : string) (expected : 'a) (actual : 'a) : unit =
  Format.printf "%s: Expected: %a, Actual: %a, Correct %b\n"
    label pp expected pp actual (eq expected actual)

let part1 rotations =
  let module R = Rotation in
  let rec helper sum pos = function
    | [] -> sum
    | h :: tail ->
        let pos' = R.rotate pos h in
        let sum' = if pos' = 0 then sum + 1 else sum in
        helper sum' pos' tail
  in
  let answer = helper 0 50 rotations in
    print_answer ~pp:Format.pp_print_int "Part 1" 1191 answer

let part2 rotations =
  let module R = Rotation in
  let rec helper sum pos = function
    | [] -> sum
    | r :: tail ->
        let pos' = R.rotate pos r in
        let sum' = sum
          + R.amt r / 100
          + if pos' = 0 then 1 else 0
          + match r with
              | R _ when pos' < pos && pos' <> 0 -> 1
              | L _ when pos' > pos && pos <> 0 -> 1
              | _ -> 0
        in
        helper sum' pos' tail
  in
  let answer = helper 0 50 rotations in
    print_answer ~pp:Format.pp_print_int "Part 2" 6858 answer

let () =
  let rotations = fold_stdin_lines (fun acc s -> Rotation.parse s :: acc) [] |> List.rev in
  part1 rotations;
  part2 rotations;
