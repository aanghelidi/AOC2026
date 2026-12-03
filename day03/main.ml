let parse path =
  In_channel.with_open_text path In_channel.input_lines |> Array.of_list

let tree_columns line =
  String.to_seqi line
  |> Seq.filter_map (fun (c, ch) -> if ch = '#' then Some c else None)
  |> Array.of_seq

let count_squares_within grid =
  let t_columns = Array.map tree_columns grid in
  let n = Array.length grid - 1 in
  let count = ref 0 in
  for i = 0 to n do
    let m = Array.length t_columns.(i) - 1 in
    for j = 0 to m do
      for k = j + 1 to m do
        let x1 = t_columns.(i).(j) and x2 = t_columns.(i).(k) in
        let side_length = x2 - x1 in
        if
          i + side_length <= n
          && grid.(i + side_length).[x1] = '#'
          && grid.(i + side_length).[x2] = '#'
        then incr count
      done
    done
  done;
  !count

let tree_positions grid =
  Array.to_seqi grid
  |> Seq.concat_map (fun (r, line) ->
      String.to_seqi line
      |> Seq.filter_map (fun (c, ch) -> if ch = '#' then Some (r, c) else None))
  |> Array.of_seq

let is_tree grid r c =
  r >= 0
  && r < Array.length grid
  && c >= 0
  && c < String.length grid.(r)
  && grid.(r).[c] = '#'

let count_rotated_squares_within grid =
  let trees = tree_positions grid in
  let n = Array.length trees in
  let count = ref 0 in
  for i = 0 to n - 1 do
    for j = 0 to n - 1 do
      if i <> j then begin
        let y1, x1 = trees.(i) and y2, x2 = trees.(j) in
        let dr = y2 - y1 and dc = x2 - x1 in
        if is_tree grid (y1 - dc) (x1 + dr) && is_tree grid (y2 - dc) (x2 + dr)
        then incr count
      end
    done
  done;
  !count / 4

let () =
  let grid = parse "input.txt" in
  Printf.printf "Part 1: %d\n" (count_squares_within grid);
  Printf.printf "Part 2: %d\n" (count_rotated_squares_within grid)
