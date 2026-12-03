open Core

let part1 (lines : string list) : string =
  let matrix = Array.of_list lines |> Array.map ~f:String.to_array in
  let n = Array.length matrix in
  let m = Array.length matrix.(0) in
  let cells =
    Array.cartesian_product (Array.init n ~f:Fn.id) (Array.init m ~f:Fn.id)
  in
  Array.fold cells ~init:0 ~f:(fun acc (x1, y1) ->
      Array.fold cells ~init:acc ~f:(fun acc (x2, y2) ->
          (* Horrible way of writing ocaml, but I'm too lazy to do it properly*)
          match
            ( matrix.(x1).(y1),
              matrix.(x1).(y2),
              matrix.(x2).(y1),
              matrix.(x2).(y2),
              y1 - x1 - (y2 - x2),
              x1 < x2 )
          with
          | '#', '#', '#', '#', 0, true -> acc + 1
          | _ -> acc))
  |> Int.to_string

let part2 (lines : string list) : string =
  let matrix = Array.of_list lines |> Array.map ~f:String.to_array in
  let n = Array.length matrix in
  let m = Array.length matrix.(0) in
  let cells =
    Array.cartesian_product (Array.init n ~f:Fn.id) (Array.init m ~f:Fn.id)
  in
  Array.fold cells ~init:0 ~f:(fun acc (x1, y1) ->
      Array.fold cells ~init:acc ~f:(fun acc (x2, y2) ->
          if [%equal: int * int] (x1, y1) (x2, y2) then acc
          else
            let dx = x2 - x1 in
            let dy = y2 - y1 in
            let corners =
              List.fold_map
                [ (0, 0); (dx, dy); (dy, -dx); (-dx, -dy) ]
                ~init:(x1, y1)
                ~f:(fun (curr_x, curr_y) (dx, dy) ->
                  ((curr_x + dx, curr_y + dy), (curr_x + dx, curr_y + dy)))
              |> snd
            in
            if
              List.for_all corners ~f:(fun (x, y) ->
                  0 <= x && x < n && 0 <= y && y < m
                  && Char.equal matrix.(x).(y) '#')
            then acc + 1
            else acc))
  |> (fun x -> x / 4)
  |> Int.to_string
