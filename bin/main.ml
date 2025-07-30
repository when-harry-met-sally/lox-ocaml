type token_kind = EOF 
  | LEFT_PAREN 
  | RIGHT_PAREN 
  [@@deriving show]
(* Preprocessing for easy logs. *)

type token = { kind : token_kind; line_number: int} [@@deriving show]

let _scan_line (line: string) (line_number: int): token list =
let new_token kind = ({kind;line_number}) in
let rec _scan_tokens (text : char list) (acc : token list): token list =
  match text with
  | ' ' :: rest -> _scan_tokens rest acc 
  | '(' :: rest -> _scan_tokens rest (new_token LEFT_PAREN::acc)
  | ')' :: rest -> _scan_tokens rest (new_token RIGHT_PAREN::acc)
  | [] -> List.rev (new_token EOF ::acc)
  | unknown:: _ -> failwith ("Unexpected character: " ^ (String.make 1 unknown))
    in _scan_tokens (String.to_seq line |> List.of_seq) []


let scan (line: string) : token list = _scan_line line 1

let print_tokens (tokens : token list) =
  List.iter (fun ab -> ab |> show_token |> print_endline) tokens

let () = print_tokens (scan "Hello, World!")
