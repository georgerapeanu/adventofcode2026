open Core

(* I dont think this is correct tbh, because a ? might match against different character, but yolo *)
(* let get_repeating_period s ~equal = *)
(*   let n = String.length s in *)
(*   let s_array = String.to_array s in *)
(*   let kmp = Array.init n ~f:(Fn.const 0) in *)
(*   Array.init n ~f:Fn.id *)
(*   |> Array.iter ~f:(fun i -> *)
(*       if i = 0 then () *)
(*       else *)
(*         let rec get_kmp_value k = *)
(*           if equal s_array.(k) s_array.(i) then k + 1 *)
(*           else if k > 0 then get_kmp_value kmp.(k - 1) *)
(*           else 0 *)
(*         in *)
(*         kmp.(i) <- get_kmp_value kmp.(i - 1)); *)
(*   print_s [%sexp (kmp : int array)]; *)
(*   n - kmp.(n - 1) *)

(* let equal c1 c2 = *)
(*   match (c1, c2) with *)
(*   | '?', _ -> true *)
(*   | _, '?' -> true *)
(*   | c1, c2 -> Char.equal c1 c2 *)

(* This wasn't correct, becuase of strings like o?v, which will match ? with both. Sad. *)

let get_repeating_period s =
  let n = String.length s in
  List.init n ~f:(( + ) 1)
  |> List.find_exn ~f:(fun candidate_period ->
      let (settled_chars : [ `Settled of char | `Unsettled ] array) =
        Array.init candidate_period ~f:(Fn.const `Unsettled)
      in
      String.for_alli s ~f:(fun i c ->
          match (settled_chars.(i % candidate_period), c) with
          | _, '?' -> true
          | `Unsettled, c ->
              settled_chars.(i % candidate_period) <- `Settled c;
              true
          | `Settled settled, c when Char.equal settled c -> true
          | `Settled _, _ -> false))

let part1 (lines : string list) : string =
  List.sum (module Int) lines ~f:get_repeating_period |> Int.to_string

let part2 (lines : string list) : string =
  String.concat lines |> get_repeating_period |> Int.to_string
