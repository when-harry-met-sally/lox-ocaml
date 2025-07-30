type token_kind = EOF 
  | LEFT_PAREN 
  | RIGHT_PAREN 
  [@@deriving show]
type token = { kind : token_kind } [@@deriving show]

let rec _scan (line : char list) (acc : token list): token list =
  match  line with
  | '(' :: rest -> _scan rest ({kind=LEFT_PAREN}::acc)
  | ')' :: rest -> _scan rest ({kind=RIGHT_PAREN}::acc)
  | [] -> List.rev ( {kind = EOF }::acc)
  | unknown:: _ -> failwith ("Unexpected character: " ^ (String.make 1 unknown))

let scan (line: string) : token list = _scan (String.to_seq line |> List.of_seq) []

let print_tokens (tokens : token list) =
  List.iter (fun ab -> ab |> show_token |> print_endline) tokens

let () = print_tokens (scan "Hello, World!")
