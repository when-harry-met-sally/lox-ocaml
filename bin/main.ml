type token_kind = 
  (* SINGLE CHAR TOKEN *)
  | LEFT_PAREN 
  | RIGHT_PAREN 
  | LEFT_BRACE 
  | RIGHT_BRACE 
  | COMMA
  | DOT
  | MINUS
  | PLUS
  | SEMICOLON
  | SLASH
  | STAR
(* SINGLE OR MULTI CHAR TOKEN *)
  | BANG
  | BANG_EQUAL
  | EQUAL
  | EQUAL_EQUAL
  | GREATER
  | GREATER_EQUAL
  | LESS
  | LESS_EQUAL
  (* LITERALS *)
  | IDENTIFIER
  | STRING
  | NUMBER
  (* KEYWORDS *)
  | AND
  | CLASS
  | ELSE
  | FALSE
  | FUN
  | FOR
  | IF
  | NIL
  | OR
  | PRINT
  | RETURN
  | SUPER
  | THIS
  | TRUE
  | VAR
  | WHILE

  | EOF 

[@@deriving show] [@@warning "-37"]
(* Preprocessing for easy logs. Warning -37 ignores *)

type token = { kind : token_kind; line_number: int; literal:string option} [@@deriving show]

let _scan_line (line: string) (line_number: int): token list =
let new_token kind chars =
  let literal = Some (String.of_seq (List.to_seq chars)) in
  { kind; line_number; literal } in
let rec _scan_tokens (text : char list) (acc : token list): token list =
  match text with
(* SPACES *)
(* TODO: Multi char spaces *)
  | ' ' :: rest -> _scan_tokens rest acc 

(* MULTI CHAR TOKENS *)
(* this part is annoying because our literal type is just a char right now. *)
| ('!' :: '=' :: rest) as hd ->
    _scan_tokens rest (new_token BANG_EQUAL hd :: acc)
| ('=' :: '=' :: rest) as hd ->
    _scan_tokens rest (new_token EQUAL_EQUAL hd :: acc)
| ('>' :: '=' :: rest) as hd ->
    _scan_tokens rest (new_token GREATER_EQUAL hd :: acc)
| ('<' :: '=' :: rest) as hd ->
    _scan_tokens rest (new_token LESS_EQUAL hd :: acc)
(* AMBIGIOUS SINGLE CHAR TOKENS *)
    | '!' as hd :: rest -> _scan_tokens rest (new_token BANG [hd]::acc)
    | '=' as hd:: rest -> _scan_tokens rest (new_token EQUAL [hd]::acc)
    |'>' as hd:: rest -> _scan_tokens rest (new_token GREATER [hd]::acc)
    |'<' as hd:: rest -> _scan_tokens rest (new_token LESS [hd]::acc)
(* SINGLE CHAR TOKENS   *)
    | '(' as hd :: rest -> _scan_tokens rest (new_token LEFT_PAREN [hd]::acc)
    | ')' as hd:: rest -> _scan_tokens rest (new_token RIGHT_PAREN [hd]::acc)
    |'[' as hd:: rest -> _scan_tokens rest (new_token LEFT_BRACE [hd]::acc)
    |']' as hd:: rest -> _scan_tokens rest (new_token RIGHT_BRACE [hd]::acc)
    |',' as hd:: rest -> _scan_tokens rest (new_token COMMA [hd]::acc)
    |'.' as hd:: rest -> _scan_tokens rest (new_token DOT [hd]::acc)
    |'-' as hd:: rest -> _scan_tokens rest (new_token MINUS [hd]::acc)
    |'+' as hd:: rest -> _scan_tokens rest (new_token PLUS [hd]::acc)
    |';' as hd:: rest -> _scan_tokens rest (new_token SEMICOLON [hd]::acc)
    |'/' as hd:: rest -> _scan_tokens rest (new_token SLASH [hd]::acc)
    |'*' as hd:: rest -> _scan_tokens rest (new_token STAR [hd]::acc)
(* KEYWORDS    *)
| ('a' :: 'n' :: 'd' :: rest) as hd ->
    _scan_tokens rest (new_token AND hd :: acc)
| ('c' :: 'l' :: 'a' :: 's' :: 's':: rest) as hd ->
    _scan_tokens rest (new_token CLASS hd :: acc)
| ('e' :: 'l' :: 's' :: 'e' :: rest) as hd ->
    _scan_tokens rest (new_token ELSE hd :: acc)
| ('f' :: 'a' :: 'l' :: 's' :: 'e':: rest) as hd ->
    _scan_tokens rest (new_token FALSE hd :: acc)
| ('f' :: 'u' :: 'n' :: rest) as hd ->
    _scan_tokens rest (new_token FUN hd :: acc)
| ('f' :: 'o' :: 'r' :: rest) as hd ->
    _scan_tokens rest (new_token FOR hd :: acc)
| ('i' :: 'f' :: rest) as hd ->
    _scan_tokens rest (new_token IF hd :: acc)
| ('n' :: 'i' :: 'l':: rest) as hd ->
    _scan_tokens rest (new_token NIL hd :: acc)
| ('o' :: 'r' :: rest) as hd ->
    _scan_tokens rest (new_token OR hd :: acc)
| ('p' :: 'r' :: 'i' :: 'n' :: 't' :: rest) as hd ->
    _scan_tokens rest (new_token PRINT hd :: acc)
| ('r' :: 'e' :: 't' :: 'u' :: 'r' :: 'n':: rest) as hd ->
    _scan_tokens rest (new_token RETURN hd :: acc)
| ('s' :: 'u' :: 'p' :: 'e' :: 'r' :: rest) as hd ->
    _scan_tokens rest (new_token SUPER hd :: acc)
| ('t' :: 'h' :: 'i' :: 's' :: rest) as hd ->
    _scan_tokens rest (new_token THIS hd :: acc)
| ('t' :: 'r' :: 'u' :: 'e' :: rest) as hd ->
    _scan_tokens rest (new_token TRUE hd :: acc)
| ('v' :: 'a' :: 'r' :: rest) as hd ->
    _scan_tokens rest (new_token VAR hd :: acc)
| ('w' :: 'h' :: 'i' :: 'l' :: 'e' :: rest) as hd ->
    _scan_tokens rest (new_token WHILE hd :: acc)
  | [] -> acc
  | unknown:: _ -> failwith ("Unexpected character: " ^ (String.make 1 unknown))
    in _scan_tokens (String.to_seq line |> List.of_seq) []


let scan (line: string) : token list = List.rev ({kind = EOF; line_number = 1; literal = None }::_scan_line line 1)

let print_tokens (tokens : token list) =
  List.iter (fun ab -> ab |> show_token |> print_endline) tokens

let document = "Hello, World \n new line"

let () = print_tokens (scan document)
