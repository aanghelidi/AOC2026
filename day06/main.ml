type coordinates = { x : int; y : int }

let transformations =
  [
    (fun { x; y } -> { x; y });
    (fun { x; y } -> { x = -y; y = x });
    (fun { x; y } -> { x = -x; y = -y });
    (fun { x; y } -> { x = y; y = -x });
    (fun { x; y } -> { x; y = -y });
    (fun { x; y } -> { x = -x; y });
    (fun { x; y } -> { x = y; y = x });
    (fun { x; y } -> { x = -y; y = -x });
  ]

let add a b = { x = a.x + b.x; y = a.y + b.y }
let sub a b = { x = a.x - b.x; y = a.y - b.y }

let adjacency_of_lines lines =
  List.map
    (fun line ->
      match String.split_on_char '-' (String.trim line) with
      | [ from; targets ] ->
          ( int_of_string from,
            String.split_on_char ',' targets |> List.map int_of_string )
      | _ -> invalid_arg ("bad line: " ^ line))
    lines

let build_graph pairs =
  let max_id =
    List.fold_left (fun m (n, ns) -> List.fold_left max (max m n) ns) 0 pairs
  in
  let graph = Array.make (max_id + 1) [] in
  List.iter
    (fun (a, bs) ->
      List.iter
        (fun b ->
          graph.(a) <- b :: graph.(a);
          graph.(b) <- a :: graph.(b))
        bs)
    pairs;
  Array.map (List.sort_uniq Int.compare) graph

let degree graph node = List.length graph.(node)

let lights_with graph pred =
  Array.to_seqi graph
  |> Seq.filter (fun (node, _) -> pred (degree graph node))
  |> Seq.map fst |> List.of_seq

let bfs graph sources =
  let dist = Array.make (Array.length graph) (-1) in
  let queue = Queue.create () in

  List.iter
    (fun s ->
      dist.(s) <- 0;
      Queue.add s queue)
    sources;

  while not (Queue.is_empty queue) do
    let node = Queue.pop queue in
    List.iter
      (fun neighbour ->
        if dist.(neighbour) = -1 then begin
          dist.(neighbour) <- dist.(node) + 1;
          Queue.add neighbour queue
        end)
      graph.(node)
  done;

  dist

let find_center distances =
  let max_distance = Array.fold_left max (-1) distances in
  Option.get (Array.find_index (fun d -> d = max_distance) distances)

let grid_coords graph =
  let corners = lights_with graph (fun k -> k = 2) in
  let n_lights = lights_with graph (fun k -> k > 0) |> List.length in
  let n = n_lights |> float_of_int |> Float.sqrt |> Float.to_int in

  (* Checking that the grid is indeed squared *)
  assert (n * n = n_lights);

  let a = List.hd corners in
  let distances_a = bfs graph [ a ] in
  let b = List.find (fun c -> distances_a.(c) = n - 1) corners in
  let distances_b = bfs graph [ b ] in

  fun node ->
    let da = distances_a.(node) and db = distances_b.(node) in
    { x = (da + db - (n - 1)) / 2; y = (da - db + (n - 1)) / 2 }

let orient coords anchors =
  let first_id, first_target = List.hd anchors in
  let apply transform = first_id |> coords |> transform |> sub first_target in
  let fits transform =
    List.for_all
      (fun (id, target) ->
        transform |> apply |> add (id |> coords |> transform) = target)
      anchors
  in
  let transform = List.find fits transformations in
  let shift = apply transform in

  fun node -> node |> coords |> transform |> add shift

let parse path =
  In_channel.with_open_text path In_channel.input_lines
  |> adjacency_of_lines |> build_graph

let () =
  let graph = parse "input.txt" in

  let border = lights_with graph (fun k -> k > 0 && k < 4) in
  let ans = border |> bfs graph |> find_center in
  Printf.printf "Part 1: %d\n" ans;

  let coords = grid_coords graph in
  let anchors =
    [
      (* (1, { x = 11; y = 20 }); *)
      (* (2, { x = 10; y = 22 }); *)
      (* (3, { x = 12; y = 20 }); *)
      (1, { x = 47; y = 30 });
      (2, { x = 29; y = 59 });
      (3, { x = 56; y = 35 });
    ]
  in
  let position = orient coords anchors in
  (* let coordinate = position 7 in *)
  let coordinate = position 2026 in
  Printf.printf "Part 2: %d,%d\n" coordinate.x coordinate.y
