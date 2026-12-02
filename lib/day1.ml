open Core

let part1 (lines : string list) : string =
  List.sort_and_group lines ~compare:String.compare
  |> List.map ~f:(fun occurrences ->
      (List.length occurrences, List.hd_exn occurrences |> Int.of_string))
  |> List.sort ~compare:[%compare: int * int]
  |> List.rev
  |> (fun l -> List.take l 3)
  |> List.map ~f:snd |> List.reduce ~f:( * ) |> Option.value_exn
  |> Int.to_string

let part2 (lines : string list) : string =
  List.sort_and_group lines ~compare:String.compare
  |> List.map ~f:(fun occurrences ->
      (List.length occurrences, List.hd_exn occurrences |> Int.of_string))
  |> List.sort ~compare:[%compare: int * int]
  |> (fun l -> List.take l 3)
  |> List.map ~f:snd |> List.reduce ~f:( * ) |> Option.value_exn
  |> Int.to_string
