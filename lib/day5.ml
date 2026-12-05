open Core

type t =
  | Append of int
  | Mul of int
  | Div of int
  | Replace of int * int
  | Oct
  | Backspace

let t_parser =
  let open Angstrom in
  let parsers =
    List.map
      [
        lift
          (fun x -> Append x)
          (satisfy Char.is_digit >>| String.of_char >>| int_of_string);
        lift
          (fun x -> Mul x)
          (char '*' *> satisfy Char.is_digit
          >>| String.of_char >>| int_of_string);
        lift
          (fun x -> Div x)
          (char '/' *> satisfy Char.is_digit
          >>| String.of_char >>| int_of_string);
        lift2
          (fun x y -> Replace (x, y))
          (satisfy Char.is_digit >>| String.of_char >>| int_of_string
         <* string "->")
          (satisfy Char.is_digit >>| String.of_char >>| int_of_string);
        string "oct" *> return Oct;
        string "bksp" *> return Backspace;
      ]
      ~f:(fun parser -> char '[' *> parser <* char ']')
  in
  choice parsers

let t_list_parser =
  let open Angstrom in
  fix (fun t_list_parser ->
      choice
        [
          lift2 List.cons (t_parser <* char ' ') t_list_parser;
          lift List.singleton t_parser;
          return [];
        ])

let t_list_of_string s =
  Angstrom.parse_string t_list_parser s ~consume:All |> Result.ok_or_failwith

let apply ~acc = function
  | Append x -> (acc * 10) + x
  | Mul x -> acc * x
  | Div x -> acc / x
  | Replace (x, y) ->
      Int.to_string acc
      |> StringLabels.replace_all ~sub:(Int.to_string x) ~by:(Int.to_string y)
      |> Int.of_string
  | Oct -> Printf.sprintf "%o" acc |> Int.of_string
  | Backspace -> acc / 10

let eval t_list =
  let rec eval_inner ~acc = function
    | [] -> acc
    | t :: tl -> eval_inner tl ~acc:(apply t ~acc)
  in
  eval_inner t_list ~acc:0

let part1 (lines : string list) : string =
  let buttons = List.concat_map lines ~f:t_list_of_string in
  List.cartesian_product buttons buttons
  |> List.cartesian_product buttons
  |> List.fold ~init:Int.Set.empty ~f:(fun acc (a, (b, c)) ->
      Set.add acc (eval [ a; b; c ]))
  |> Set.sum (module Int) ~f:Fn.id
  |> Int.to_string

let part2 (lines : string list) : string =
  let buttons = List.concat_map lines ~f:t_list_of_string in
  let visited = Int.Hash_set.create () in
  let apply t ~acc =
    let result = apply t ~acc in
    if result >= 10000 then acc else result
  in
  let to_visit = Queue.create () in
  Queue.enqueue to_visit 0;
  Hash_set.add visited 0;
  let rec bfs () =
    match Queue.dequeue to_visit with
    | None -> ()
    | Some x ->
        List.iter buttons ~f:(fun button ->
            let neighbor = apply button ~acc:x in
            if not (Hash_set.mem visited neighbor) then (
              Hash_set.add visited neighbor;
              Queue.enqueue to_visit neighbor));
        bfs ()
  in
  bfs ();
  Hash_set.sum (module Int) visited ~f:Fn.id |> Int.to_string
