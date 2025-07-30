type token_kind = EOF 
  | LEFT_PAREN 
  | RIGHT_PAREN 
  [@@deriving show]
(* Preprocessing for easy logs. *)

type token = { kind : token_kind; line_number: int; literal:char option} [@@deriving show]


let _scan_line (line: string) (line_number: int): token list =
  let new_token kind literal = ({kind;line_number; literal = Some literal}) in
let rec _scan_tokens (text : char list) (acc : token list): token list =
  match text with
  | ' ' :: rest -> _scan_tokens rest acc 
  | '(' as hd :: rest -> _scan_tokens rest (new_token LEFT_PAREN hd::acc)
  | ')' as hd:: rest -> _scan_tokens rest (new_token RIGHT_PAREN hd::acc)
  | [] -> acc
  | unknown:: _ -> failwith ("Unexpected character: " ^ (String.make 1 unknown))
    in _scan_tokens (String.to_seq line |> List.of_seq) []


let scan (line: string) : token list = List.rev ({kind = EOF; line_number = 1; literal = None }::_scan_line line 1)

let print_tokens (tokens : token list) =
  List.iter (fun ab -> ab |> show_token |> print_endline) tokens

let document = "Hello, World \n new line"

let () = print_tokens (scan document)
