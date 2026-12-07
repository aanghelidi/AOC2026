type position = { x : int; y : int }

let add a b = { x = a.x + b.x; y = a.y + b.y }
let mid a b = { x = (a.x + b.x) / 2; y = (a.y + b.y) / 2 }

type definition =
  | At of position
  | Offset of position * string
  | Between of string * string

type instruction = string * definition

let position_of_string s = Scanf.sscanf s "%d,%d" (fun x y -> { x; y })

let parse_line line : instruction =
  match line |> String.trim |> String.split_on_char ' ' with
  | [ name; "is"; "at"; coords ] -> (name, At (position_of_string coords))
  | [ name; "is"; offset; "from"; other ] ->
      (name, Offset (position_of_string offset, other))
  | [ name; "is"; "between"; a; "and"; b ] -> (name, Between (a, b))
  | _ -> invalid_arg ("Error during line parsing: " ^ line)

let locate table =
  let cache = Hashtbl.create (Hashtbl.length table) in
  let rec aux name =
    match Hashtbl.find_opt cache name with
    | Some p -> p
    | None ->
        let p =
          match Hashtbl.find table name with
          | At p -> p
          | Offset (offset, other) -> add offset (aux other)
          | Between (a, b) -> mid (aux a) (aux b)
        in
        Hashtbl.replace cache name p;
        p
  in
  aux

let parse path = In_channel.with_open_text path In_channel.input_lines

let () =
  let instructions = parse "input.txt" |> List.map parse_line in
  let table = instructions |> List.to_seq |> Hashtbl.of_seq in

  let shovel_coords = locate table "SHOVEL" in
  Printf.printf "Part 1: %d,%d\n" shovel_coords.x shovel_coords.y;
