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

type token = {
  kind : token_kind;
  line_number : int;
  literal : char list option;
}
[@@deriving show]

let scan_line (text : char list) (line_number : int) (tokens : token list) :
    char list * token list =
  let new_token kind (chars : char list) : token =
    let literal = Some chars in
    { kind; line_number; literal }
  in
  let rec _scan_line (r : char list) (t : token list) =
    match r with
    | [] -> ([], t)
    (* SPACES *)
    | '(' :: rest as hd -> _scan_line rest (new_token LEFT_PAREN hd :: t)
    | ' ' :: rest -> _scan_line rest t
    (* KEYWORDS    *)
    | unknown :: _ -> failwith ("Unexpected character: " ^ String.make 1 unknown)
  in
  _scan_line text tokens

let rec _scan (text : char list) (line_number : int) (tokens : token list) :
    char list * int * token list =
  let rest, line_tokens = scan_line text line_number tokens in
  let all_tokens = List.rev_append line_tokens tokens in
  match rest with
  | [] -> ([], line_number, all_tokens)
  | _ -> _scan rest (line_number + 1) all_tokens

let scan (text : string) : token list =
  let parsed_text = String.to_seq text |> List.of_seq in
  let _, line_number, tokens = _scan parsed_text 1 [] in
  let eof_token = { kind = EOF; line_number; literal = None } in
  List.rev (eof_token :: tokens)

(* UTIL *)
let print_tokens (tokens : token list) =
  List.iter (fun ab -> ab |> show_token |> print_endline) tokens

let document = "( ("
let () = print_tokens (scan document)
