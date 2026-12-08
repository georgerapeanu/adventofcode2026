open Core

type t = { seed : string; start : int; length : int }

let t_of_input lines =
  let lines = List.to_array lines in
  {
    seed = String.split lines.(0) ~on:' ' |> List.last_exn;
    start =
      ( String.split lines.(1) ~on:' ' |> List.last_exn |> Int.of_string
      |> fun x -> x - 1 );
    length = String.split lines.(2) ~on:' ' |> List.last_exn |> Int.of_string;
  }

let _naive_algorithm t =
  let rec extend seed ~start ~step =
    if String.length seed > t.start + t.length then
      String.sub seed ~pos:t.start ~len:t.length
    else
      extend
        (seed ^ (String.sub seed ~pos:start ~len:step |> String.rev))
        ~start:(start + 1) ~step:(step + 1)
  in
  extend t.seed ~start:0 ~step:1

let rec peek seed ~pos =
  let l = String.length seed in
  if pos < l then String.get seed pos
  else
    (* 1 + 2 + .. + k <= pos - |s| < 1 + 2 + .. + (k + 1)
       k*(k + 1) / 2 <= pos - |s| < (k + 1) * (k + 2) / 2
    *)
    let approx_k = sqrt (Float.of_int (2 * (pos - l))) |> Float.to_int in
    let candidate_ks = [ approx_k - 1; approx_k; approx_k + 1 ] in
    let k =
      List.find_exn candidate_ks ~f:(fun k ->
          k * (k + 1) / 2 <= pos - l && pos - l < (k + 1) * (k + 2) / 2)
    in
    peek seed ~pos:(l + ((k + 1) * (k + 2) / 2) - 1 - pos + k)

let part1 (lines : string list) : string =
  let t = t_of_input lines in
  List.init t.length ~f:(fun x -> peek t.seed ~pos:(x + t.start))
  |> String.of_list

let part2 (lines : string list) : string =
  let t = t_of_input lines in
  List.init t.length ~f:(fun x ->
      peek t.seed ~pos:(x + t.start + 100000000000000))
  |> String.of_list
