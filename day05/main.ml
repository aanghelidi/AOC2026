type op = Append | Multiply | Divide | Substitute | Octal | Backspace
type button = { operation : op; values : int list }

module IntSet = Set.Make (Int)

let op_of_string = function
  | "[oct]" -> Octal
  | "[bksp]" -> Backspace
  | c when String.contains c '>' -> Substitute
  | c when String.contains c '/' -> Divide
  | c when String.contains c '*' -> Multiply
  | _ -> Append

let values_of_string s =
  let nums_pattern = Re.Perl.compile_pat "-?\\d+" in
  Re.matches nums_pattern s |> List.map int_of_string

let button_of_string s =
  { operation = op_of_string s; values = values_of_string s }

let parse path =
  In_channel.with_open_text path In_channel.input_all
  |> String.trim |> String.split_on_char ' '

let num_to_char n = char_of_int (int_of_char '0' + n)

let press { operation; values } v =
  match (operation, values) with
  | Append, [ a ] ->
      if v = 0 then a else int_of_string (string_of_int v ^ string_of_int a)
  | Multiply, [ a ] -> v * a
  | Divide, [ a ] -> v / a
  | Substitute, [ a; b ] ->
      String.map
        (fun c -> if c = num_to_char a then num_to_char b else c)
        (string_of_int v)
      |> int_of_string
  | Octal, _ -> Printf.sprintf "%o" v |> int_of_string
  | Backspace, _ -> v / 10
  | _ -> invalid_arg "malformed button"

let step buttons current =
  let press_all v found =
    List.fold_left (fun found b -> IntSet.add (press b v) found) found buttons
  in
  let pressed = IntSet.fold press_all current IntSet.empty in
  IntSet.union current pressed

let simulate n_presses buttons =
  let rec aux acc = function 0 -> acc | n -> aux (step buttons acc) (n - 1) in
  aux (IntSet.singleton 0) n_presses

let press_allowed b v =
  let r = press b v in
  if r > 9999 then v else r

let reachable_numbers buttons =
  let seen = Array.make 10000 false in
  let queue = Queue.create () in
  seen.(0) <- true;
  Queue.add 0 queue;
  while not (Queue.is_empty queue) do
    let v = Queue.pop queue in
    List.iter
      (fun b ->
        let r = press_allowed b v in
        if not seen.(r) then (
          seen.(r) <- true;
          Queue.add r queue))
      buttons
  done;
  seen

let () =
  let buttons = parse "input.txt" |> List.map button_of_string in

  let ans = IntSet.fold ( + ) (simulate 3 buttons) 0 in
  Printf.printf "Part 1: %d\n" ans;

  let ans2 =
    buttons |> reachable_numbers |> Array.to_seqi |> Seq.filter snd
    |> Seq.map fst |> Seq.fold_left ( + ) 0
  in
  Printf.printf "Part 2: %d\n" ans2
