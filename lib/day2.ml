open Core

let eval_distance program =
  let offsets =
    String.to_list "roygbv"
    |> List.mapi ~f:(fun i c -> (c, i))
    |> Char.Map.of_alist_exn
  in

  String.fold program ~init:(~dist:0, ~curr:0) ~f:(fun (~dist, ~curr) c ->
      let next = Map.find_exn offsets c in
      if next = curr then (~dist:(dist + 6), ~curr)
      else (~dist:(dist + ((next - curr + 6) % 6)), ~curr:next))
  |> fun (~dist, ~curr:_) -> dist

let part1 (lines : string list) : string =
  List.hd_exn lines |> eval_distance |> Int.to_string

let part2 (lines : string list) : string =
  let all_offset_rotations =
    List.map [ "roygbv"; "oygbvr"; "ygbvro"; "gbvroy"; "bvroyg"; "vroygb" ]
      ~f:(fun order ->
        String.to_list order
        |> List.mapi ~f:(fun i c -> (c, i))
        |> Char.Map.of_alist_exn)
  in

  List.map all_offset_rotations ~f:(fun offsets ->
      List.hd_exn lines |> String.to_list
      |> List.sort
           ~compare:
             (Comparable.lift Int.compare ~f:(fun c -> -Map.find_exn offsets c))
      |> String.of_list)
  |> List.map ~f:eval_distance
  |> List.max_elt ~compare:Int.compare
  |> Option.value_exn |> Int.to_string
