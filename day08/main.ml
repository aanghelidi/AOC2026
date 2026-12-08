type element = Seed of string | Start of int | Length of int
type state = { seed : string; pw_start : int; pw_length : int }

let element_of_line line : element =
  match line |> String.trim |> String.split_on_char ':' with
  | [ "Seed"; seed ] -> Seed (seed |> String.trim)
  | [ "Password start"; start ] -> Start (start |> String.trim |> int_of_string)
  | [ "Password length"; length ] ->
      Length (length |> String.trim |> int_of_string)
  | _ -> invalid_arg "Error while parsing line"

let parse path =
  match
    In_channel.with_open_text path In_channel.input_lines
    |> List.map element_of_line
  with
  | [ Seed seed; Start pw_start; Length pw_length ] ->
      { seed; pw_start; pw_length }
  | _ -> invalid_arg "expected seed, start and length lines"

let build_prefix seed target =
  let b = Buffer.create (max 16 target) in
  Buffer.add_string b seed;
  let rec grow n =
    if Buffer.length b < target then (
      Buffer.add_string b
        (String.init n (fun i -> Buffer.nth b ((2 * n) - 2 - i)));
      grow (n + 1))
  in
  grow 1;
  b

let step_of l0 p =
  let len n = l0 + (n * (n + 1) / 2) in
  let rec b_search lo hi =
    if hi - lo = 1 then hi
    else
      let mid = lo + ((hi - lo) / 2) in
      if len mid > p then b_search lo mid else b_search mid hi
  in
  b_search 0 1_000_000_000

let password_at state start =
  let l0 = String.length state.seed in
  let first = start - 1 in
  let last = first + state.pw_length - 1 in
  let n_max = if last < l0 then 0 else step_of l0 last in
  let prefix = build_prefix state.seed (max l0 ((2 * n_max) - 1)) in
  let letter p =
    if p < Buffer.length prefix then Buffer.nth prefix p
    else
      let n = step_of l0 p in
      let k = p - (l0 + ((n - 1) * n / 2)) in
      Buffer.nth prefix ((2 * n) - 2 - k)
  in
  String.init state.pw_length (fun i -> letter (first + i))

let () =
  let state = parse "input.txt" in
  let ans = password_at state state.pw_start in
  Printf.printf "Part 1: %s\n" ans;
  let ans2 = password_at state (state.pw_start + 100_000_000_000_000) in
  Printf.printf "Part 2: %s\n" ans2

