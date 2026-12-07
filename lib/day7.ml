open Core

type t =
  | Coords of (int * int)
  | Relative of string * (int * int)
  | Midway of string * string
[@@deriving sexp]

let t_parser =
  let open Angstrom in
  let identifier = take_while1 (function ' ' -> false | _ -> true) in
  let coord =
    take_while1 (function '+' | '-' | '0' .. '9' -> true | _ -> false)
    >>| Int.of_string
  in
  let coords = lift2 (fun x y -> (x, y)) coord (char ',' *> coord) in
  choice
    [
      lift2
        (fun s coords -> (s, Coords coords))
        (identifier <* string " is at ")
        coords;
      lift3
        (fun s coords rel -> (s, Relative (rel, coords)))
        (identifier <* string " is ")
        coords
        (string " from " *> identifier);
      lift3
        (fun s a b -> (s, Midway (a, b)))
        (identifier <* string " is between ")
        identifier
        (string " and " *> identifier);
    ]

module Gauss = struct
  type t = {
    n : int;
    m : int;
    coefs : float array array;
    results : float array;
    mutable solution : float array;
  }

  let create n m =
    {
      n;
      m;
      coefs = Array.init n ~f:(fun _ -> Array.init m ~f:(Fn.const 0.));
      results = Array.init n ~f:(Fn.const 0.);
      solution = [||];
    }

  let set_coef t x y v = t.coefs.(x).(y) <- v
  let set_result t x v = t.results.(x) <- v

  (* May god forgive me for this vibe coded mess. *)
  let solve t =
    let pivot_for_col = Array.init t.m ~f:(Fn.const (-1)) in
    List.init t.m ~f:Fn.id
    |> List.fold ~init:0 ~f:(fun current_row col ->
        let pivot =
          List.init (t.n - current_row) ~f:(( + ) current_row)
          |> List.find ~f:(fun row -> Float.(abs t.coefs.(row).(col) > 1e-9))
        in
        match pivot with
        | None -> current_row
        | Some p ->
            let tmp_row = t.coefs.(current_row) in
            t.coefs.(current_row) <- t.coefs.(p);
            t.coefs.(p) <- tmp_row;
            let tmp_res = t.results.(current_row) in
            t.results.(current_row) <- t.results.(p);
            t.results.(p) <- tmp_res;
            let scale = t.coefs.(current_row).(col) in
            Array.iteri t.coefs.(current_row) ~f:(fun j v ->
                t.coefs.(current_row).(j) <- v /. scale);
            t.results.(current_row) <- t.results.(current_row) /. scale;
            List.init t.n ~f:Fn.id
            |> List.filter ~f:(fun row -> row <> current_row)
            |> List.iter ~f:(fun row ->
                let factor = t.coefs.(row).(col) in
                Array.iteri t.coefs.(current_row) ~f:(fun j pv ->
                    t.coefs.(row).(j) <- t.coefs.(row).(j) -. (factor *. pv));
                t.results.(row) <-
                  t.results.(row) -. (factor *. t.results.(current_row)));
            pivot_for_col.(col) <- current_row;
            current_row + 1)
    |> ignore;
    t.solution <-
      Array.init t.m ~f:(fun col ->
          if pivot_for_col.(col) >= 0 then t.results.(pivot_for_col.(col))
          else Float.nan)

  let get t idx = t.solution.(idx)
end

let solve input =
  let identifiers, constraints =
    List.fold_map input ~init:[] ~f:(fun acc line ->
        let source, t =
          Angstrom.parse_string t_parser line ~consume:All
          |> Result.ok_or_failwith
        in
        match t with
        | Coords _ -> ([ source ] @ acc, (source, t))
        | Relative (s, _) -> ([ source; s ] @ acc, (source, t))
        | Midway (a, b) -> ([ source; a; b ] @ acc, (source, t)))
  in
  let identifiers_to_id =
    List.dedup_and_sort identifiers ~compare:String.compare
    |> List.mapi ~f:(fun i s -> (s, i))
    |> String.Map.of_alist_exn
  in
  let n = 2 * List.length constraints in
  let m = 2 * Map.length identifiers_to_id in
  let gauss = Gauss.create n m in
  List.iteri constraints ~f:(fun i (s, c) ->
      match c with
      | Coords (x, y) ->
          Gauss.set_coef gauss (i * 2) (2 * Map.find_exn identifiers_to_id s) 1.;
          Gauss.set_result gauss (i * 2) (Float.of_int x);
          Gauss.set_coef gauss
            ((i * 2) + 1)
            ((2 * Map.find_exn identifiers_to_id s) + 1)
            1.;
          Gauss.set_result gauss ((i * 2) + 1) (Float.of_int y)
      | Relative (other, (x, y)) ->
          Gauss.set_coef gauss (i * 2) (2 * Map.find_exn identifiers_to_id s) 1.;
          Gauss.set_coef gauss (i * 2)
            (2 * Map.find_exn identifiers_to_id other)
            (-1.);
          Gauss.set_result gauss (i * 2) (Float.of_int x);
          Gauss.set_coef gauss
            ((i * 2) + 1)
            ((2 * Map.find_exn identifiers_to_id s) + 1)
            1.;
          Gauss.set_coef gauss
            ((i * 2) + 1)
            ((2 * Map.find_exn identifiers_to_id other) + 1)
            (-1.);
          Gauss.set_result gauss ((i * 2) + 1) (Float.of_int y)
      | Midway (a, b) ->
          Gauss.set_coef gauss (i * 2) (2 * Map.find_exn identifiers_to_id s) 2.;
          Gauss.set_coef gauss (i * 2)
            (2 * Map.find_exn identifiers_to_id a)
            (-1.);
          Gauss.set_coef gauss (i * 2)
            (2 * Map.find_exn identifiers_to_id b)
            (-1.);
          Gauss.set_coef gauss
            ((i * 2) + 1)
            ((2 * Map.find_exn identifiers_to_id s) + 1)
            2.;
          Gauss.set_coef gauss
            ((i * 2) + 1)
            ((2 * Map.find_exn identifiers_to_id a) + 1)
            (-1.);
          Gauss.set_coef gauss
            ((i * 2) + 1)
            ((2 * Map.find_exn identifiers_to_id b) + 1)
            (-1.));
  Gauss.solve gauss;
  fun identifier ->
    let id = Map.find_exn identifiers_to_id identifier in
    (Gauss.get gauss (id * 2), Gauss.get gauss ((id * 2) + 1))

let part1 (lines : string list) : string =
  solve lines "SHOVEL" |> fun (x, y) -> [%string "%{x#Float},%{y#Float}"]

let part2 (lines : string list) : string =
  solve lines "X" |> fun (x, y) -> [%string "%{x#Float},%{y#Float}"]
