type position = { row : int; col : int }

type region = {
  grid : string array;
  height : int;
  width : int;
  robots : position list;
  shelters : position list;
}

type map = region list
type direction = Up | Down | Left | Right
type robot = { start : int; next : int array array; sheltered : bool array }

let delta = function
  | Up -> (-1, 0)
  | Down -> (1, 0)
  | Left -> (0, -1)
  | Right -> (0, 1)

let move { row; col } d =
  let dr, dc = delta d in
  { row = row + dr; col = col + dc }

let blank_line = Re.Perl.compile_pat "\n\\s*\n"

let find_all grid ch =
  Array.to_seqi grid
  |> Seq.concat_map (fun (row, line) ->
      String.to_seqi line
      |> Seq.filter_map (fun (col, c) ->
          if c = ch then Some { row; col } else None))
  |> List.of_seq

let region_of_block block : region =
  let grid = String.split_on_char '\n' block |> Array.of_list in
  {
    grid;
    height = Array.length grid;
    width = String.length grid.(0);
    robots = find_all grid '@';
    shelters = find_all grid 'S';
  }

let parse path : map =
  In_channel.with_open_text path In_channel.input_all
  |> String.trim |> Re.split blank_line |> List.map region_of_block

let walkable region { row; col } =
  row >= 0 && row < region.height && col >= 0 && col < region.width
  && region.grid.(row).[col] <> '#'

let bfs region starts =
  let dist = Array.make_matrix region.height region.width (-1) in
  let queue = Queue.create () in
  List.iter
    (fun s ->
      dist.(s.row).(s.col) <- 0;
      Queue.add s queue)
    starts;
  while not (Queue.is_empty queue) do
    let p = Queue.pop queue in
    [ Up; Down; Left; Right ]
    |> List.iter (fun d ->
        let next = move p d in
        if walkable region next && dist.(next.row).(next.col) < 0 then (
          dist.(next.row).(next.col) <- dist.(p.row).(p.col) + 1;
          Queue.add next queue))
  done;
  dist

let min_cost region =
  let cost =
    region.robots
    |> List.map (fun robot ->
        let dist = bfs region [ robot ] in
        region.shelters
        |> List.map (fun s -> dist.(s.row).(s.col))
        |> Array.of_list)
    |> Array.of_list
  in
  let shelters = List.length region.shelters in
  let memo = Hashtbl.create 1024 in
  let rec best i taken =
    if i = Array.length cost then Some 0
    else
      match Hashtbl.find_opt memo taken with
      | Some result -> result
      | None ->
          let result =
            List.init shelters Fun.id
            |> List.filter_map (fun j ->
                if taken land (1 lsl j) <> 0 || cost.(i).(j) < 0 then None
                else
                  Option.map
                    (( + ) cost.(i).(j))
                    (best (i + 1) (taken lor (1 lsl j))))
            |> List.fold_left
                 (fun acc c -> Some (Option.fold ~none:c ~some:(min c) acc))
                 None
          in
          Hashtbl.replace memo taken result;
          result
  in
  best 0 0

let directions = [| Up; Down; Left; Right |]

let robot_of region start : robot =
  let reach = bfs region [ start ] in
  let cells =
    Seq.product (Seq.init region.height Fun.id) (Seq.init region.width Fun.id)
    |> Seq.filter_map (fun (row, col) ->
        if reach.(row).(col) >= 0 then Some { row; col } else None)
    |> Array.of_seq
  in
  let id = Array.make_matrix region.height region.width (-1) in
  Array.iteri (fun i p -> id.(p.row).(p.col) <- i) cells;
  let id_of p = id.(p.row).(p.col) in
  let step p d =
    let q = move p d in
    if walkable region q then q else p
  in
  {
    start = id_of start;
    next =
      Array.map
        (fun p -> Array.map (fun d -> id_of (step p d)) directions)
        cells;
    sheltered = Array.map (fun p -> region.grid.(p.row).[p.col] = 'S') cells;
  }

let pair_distances r1 r2 =
  let n1 = Array.length r1.next and n2 = Array.length r2.next in
  let preds = Array.make_matrix n1 n2 [] in
  for a = 0 to n1 - 1 do
    for b = 0 to n2 - 1 do
      for d = 0 to 3 do
        let a' = r1.next.(a).(d) and b' = r2.next.(b).(d) in
        preds.(a').(b') <- (a, b) :: preds.(a').(b')
      done
    done
  done;
  let dist = Array.make_matrix n1 n2 (-1) in
  let queue = Queue.create () in
  for a = 0 to n1 - 1 do
    for b = 0 to n2 - 1 do
      if r1.sheltered.(a) && r2.sheltered.(b) then (
        dist.(a).(b) <- 0;
        Queue.add (a, b) queue)
    done
  done;
  while not (Queue.is_empty queue) do
    let a, b = Queue.pop queue in
    preds.(a).(b)
    |> List.iter (fun (pa, pb) ->
        if dist.(pa).(pb) < 0 then (
          dist.(pa).(pb) <- dist.(a).(b) + 1;
          Queue.add (pa, pb) queue))
  done;
  dist

module Frontier = Map.Make (Int)

let min_broadcast region =
  let robots = region.robots |> List.map (robot_of region) |> Array.of_list in
  let k = Array.length robots in
  let pairs =
    List.init k (fun i -> List.init k (fun j -> (i, j)))
    |> List.concat
    |> List.filter (fun (i, j) -> i < j)
    |> List.map (fun (i, j) -> (i, j, pair_distances robots.(i) robots.(j)))
  in
  let estimate cells =
    List.fold_left
      (fun m (i, j, dist) -> Int.max m dist.(cells.(i)).(cells.(j)))
      0 pairs
  in
  let broadcast cells d =
    Array.mapi (fun i c -> robots.(i).next.(c).(d)) cells
  in
  let home cells = Array.for_all2 (fun r c -> r.sheltered.(c)) robots cells in
  let best = Hashtbl.create 4096 in
  let add frontier g cells =
    match Hashtbl.find_opt best cells with
    | Some known when known <= g -> frontier
    | _ ->
        Hashtbl.replace best cells g;
        Frontier.update
          (g + estimate cells)
          (fun waiting -> Some ((g, cells) :: Option.value waiting ~default:[]))
          frontier
  in
  let rec search frontier =
    match Frontier.min_binding_opt frontier with
    | None -> None
    | Some (f, []) -> search (Frontier.remove f frontier)
    | Some (f, (g, cells) :: rest) ->
        let frontier = Frontier.add f rest frontier in
        if Hashtbl.find best cells < g then search frontier
        else if home cells then Some g
        else
          List.init 4 (broadcast cells)
          |> List.fold_left
               (fun frontier next -> add frontier (g + 1) next)
               frontier
          |> search
  in
  let start = Array.map (fun r -> r.start) robots in
  search (add Frontier.empty 0 start)

let () =
  let map = parse "input.txt" in
  let product cost =
    List.fold_left (fun acc r -> acc * Option.get (cost r)) 1 map
  in
  Printf.printf "Part 1: %d\n" (product min_cost);
  Printf.printf "Part 2: %d\n" (product min_broadcast)
