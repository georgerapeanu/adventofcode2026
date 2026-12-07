open Core

let row_parser =
  let open Angstrom in
  let integer =
    take_while1 (function '0' .. '9' -> true | _ -> false) >>| int_of_string
  in

  lift2
    (fun source neighbors -> (source, neighbors))
    (integer <* char '-')
    (sep_by (char ',') integer)

let get_graph lines =
  List.fold lines ~init:Int.Map.empty ~f:(fun acc row ->
      let source, neighbors =
        Angstrom.parse_string row_parser row ~consume:All
        |> Result.ok_or_failwith
      in
      List.fold neighbors ~init:acc ~f:(fun acc neighbor ->
          let acc =
            Map.update acc source ~f:(fun entry ->
                neighbor :: Option.value entry ~default:[])
          in
          Map.update acc neighbor ~f:(fun entry ->
              source :: Option.value entry ~default:[])))
  |> Map.map ~f:Int.Set.of_list

let bfs graph ~source =
  let distances = Int.Table.create () in
  let to_visit = Queue.create () in
  Queue.enqueue to_visit source;
  Hashtbl.add_exn distances ~key:source ~data:0;
  let rec bfs () =
    match Queue.dequeue to_visit with
    | None -> ()
    | Some x ->
        let d = Hashtbl.find_exn distances x in
        Map.find_exn graph x
        |> Set.iter ~f:(fun neighbor ->
            if not (Hashtbl.mem distances neighbor) then (
              Hashtbl.add_exn distances ~key:neighbor ~data:(d + 1);
              Queue.enqueue to_visit neighbor));
        bfs ()
  in
  bfs ();
  distances

let to_local_coords graph ~n =
  let corners =
    Map.to_alist graph
    |> List.filter_map ~f:(fun (x, neighbors) ->
        Option.some_if (Set.length neighbors = 2) x)
  in
  let first_corner = List.hd_exn corners in
  let adjacent_corner =
    let opposite_corner =
      bfs graph ~source:first_corner
      |> Hashtbl.to_alist
      |> List.find_map ~f:(fun (cell, d) ->
          Option.some_if (d = (2 * n) - 2) cell)
      |> Option.value_exn
    in
    List.filter corners ~f:(fun x ->
        not (List.mem [ first_corner; opposite_corner ] x ~equal:Int.equal))
    |> List.hd_exn
  in

  let first_corner_distances = bfs graph ~source:first_corner in
  let adjacent_corner_distances = bfs graph ~source:adjacent_corner in
  bfs graph ~source:first_corner
  |> Hashtbl.keys
  |> List.map ~f:(fun cell ->
      let first_distance = Hashtbl.find_exn first_corner_distances cell in
      let adjacent_distance = Hashtbl.find_exn adjacent_corner_distances cell in
      let x = (first_distance + adjacent_distance - n + 1) / 2 in
      let y = first_distance - x in
      (cell, (x, y)))

let part1 (lines : string list) : string =
  let graph = get_graph lines in
  let n = Map.length graph |> Float.of_int |> sqrt |> Float.to_int in
  to_local_coords graph ~n
  |> List.find_map ~f:(fun (cell, (x, y)) ->
      Option.some_if (x = y && x = n / 2) cell)
  |> Option.value_exn |> Int.to_string

module Vec = struct
  type t = { x : int; y : int }

  let ( - ) { x = x1; y = y1 } { x = x2; y = y2 } = { x = x1 - x2; y = y1 - y2 }
  let ( + ) { x = x1; y = y1 } { x = x2; y = y2 } = { x = x1 + x2; y = y1 + y2 }
  let of_tuple (x, y) = { x; y }
  let to_tuple { x; y } = (x, y)
  let div { x = x'; y = y' } v = { x = x' / v; y = y' / v }
end

module Matrix = struct
  type t = { a : int; b : int; c : int; d : int }

  let det { a; b; c; d } = (a * d) - (b * c)

  let det_inv { a = a'; b = b'; c = c'; d = d' } =
    { a = d'; b = -b'; c = -c'; d = a' }

  let mul { a = a1; b = b1; c = c1; d = d1 } { a = a2; b = b2; c = c2; d = d2 }
      =
    {
      a = (a1 * a2) + (b1 * c2);
      b = (a1 * b2) + (b1 * d2);
      c = (c1 * a2) + (d1 * c2);
      d = (c1 * b2) + (d1 * d2);
    }

  let mul_vec t { Vec.x; y } =
    let helper = mul t { a = x; b = 0; c = y; d = 0 } in
    { Vec.x = helper.a; y = helper.c }
end

let part2 (lines : string list) : string =
  let graph = get_graph lines in
  let n = Map.length graph |> Float.of_int |> sqrt |> Float.to_int in
  let local_coords = to_local_coords graph ~n in
  let solve ~real_coords_1 ~real_coords_2 ~real_coords_3 ~target =
    let local_vec_1 =
      List.Assoc.find_exn local_coords 1 ~equal |> Vec.of_tuple
    in
    let local_vec_2 =
      Vec.( - )
        (List.Assoc.find_exn local_coords 2 ~equal |> Vec.of_tuple)
        local_vec_1
    in
    let local_vec_3 =
      Vec.( - )
        (List.Assoc.find_exn local_coords 3 ~equal |> Vec.of_tuple)
        local_vec_1
    in
    let local_vec_target =
      Vec.( - )
        (List.Assoc.find_exn local_coords target ~equal |> Vec.of_tuple)
        local_vec_1
    in
    let real_vec_1 = Vec.of_tuple real_coords_1 in
    let real_vec_2 = Vec.(of_tuple real_coords_2 - real_vec_1) in
    let real_vec_3 = Vec.(of_tuple real_coords_3 - real_vec_1) in
    let local_change_of_basis =
      {
        Matrix.a = local_vec_2.x;
        b = local_vec_3.x;
        c = local_vec_2.y;
        d = local_vec_3.y;
      }
    in
    let real_change_of_basis =
      {
        Matrix.a = real_vec_2.x;
        b = real_vec_3.x;
        c = real_vec_2.y;
        d = real_vec_3.y;
      }
    in

    let overall_change_of_basis =
      Matrix.mul real_change_of_basis (Matrix.det_inv local_change_of_basis)
    in
    let real_vec_target =
      Vec.( + )
        (Vec.div
           (Matrix.mul_vec overall_change_of_basis local_vec_target)
           (Matrix.det local_change_of_basis))
        real_vec_1
    in
    Vec.to_tuple real_vec_target
  in
  (* print_s [%sexp (local_coords : (int * (int * int)) list)]; *)

  (* solve ~real_coords_1:(11, 20) ~real_coords_2:(10, 22) ~real_coords_3:(12, 20) *)
  (*   ~target:7 *)
  solve ~real_coords_1:(47, 30) ~real_coords_2:(29, 59) ~real_coords_3:(56, 35)
    ~target:2026
  |> fun (x, y) -> [%string "%{x#Int}, %{y#Int}"]
