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


let pp ?(pp_sep = Format.pp_print_cut) pp_v ppf s =
  Format.pp_print_list ~pp_sep:pp_sep pp_v ppf (List.of_seq s)


let max : 'a Seq.t -> 'a option = fun s ->
  match s () with
  | Seq.Nil -> None
  | Seq.Cons (x, s') ->
      Some (Seq.fold_left max x s')


let min : ?key:('a -> 'b) -> 'a Seq.t -> 'a option =
  fun ?(key = Fun.id) s ->
    let f acc x = min (key acc) (key x) in
    match s () with
    | Seq.Nil -> None
    | Seq.Cons (x, s') ->
        Some (Seq.fold_left f x s')
