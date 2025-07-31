open Token

let is_alpha c = match c with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
let is_numeric c = match c with '0' .. '9' -> true | _ -> false

let log_bad_char line_num column_num char =
  Printf.printf "Line %d, column %d: Unexpected character '%c'\n" line_num
    column_num char

let scan_line (text : char list) (line_number : int)
    (tokens_before_line : Token.t list) : char list * Token.t list =
  let rec scan_char (column_number : int) (r : char list)
      (tokens : Token.t list) =
    let next_c = column_number + 1 in
    let log = log_bad_char line_number column_number in
    let new_token kind (chars : char list) : Token.t =
      let literal = Some chars in
      { kind; line_number; literal; column_number }
    in
    let rec peek_alpha (literal : char list) (rest : char list) :
        char list * char list =
      match rest with
      | [] -> (List.rev literal, [])
      | (' ' | '\r' | '\t') :: rest2 -> (List.rev literal, rest2)
      | char :: rest2 ->
          if is_alpha char || is_numeric char || char = '_' then
            peek_alpha (char :: literal) rest2
          else
            let () = log char in
            (List.rev literal, rest2)
    in
    let rec peek_quote (literal : char list) (rest : char list) :
        char list * char list =
      match rest with
      | [] -> (List.rev literal, [])
      | '"' :: rest2 -> (List.rev literal, rest2)
      | char :: rest2 -> peek_quote (char :: literal) rest2
    in
    let rec peek_numeric (literal : char list) (rest : char list)
        (has_period : bool) : char list * char list =
      match rest with
      | [] -> (List.rev literal, [])
      | char :: rest2 ->
          if is_numeric char || char = '_' then
            peek_numeric (char :: literal) rest2 has_period
          else if char = '.' then
            if has_period = true then
              let () = log char in
              (List.rev literal, rest2)
            else peek_numeric (char :: literal) rest2 true
          else
            let () = log char in
            (List.rev literal, rest2)
    in
    let _scan_char = scan_char next_c in
    match r with
    (* EMPTY LIST *)
    | [] -> ([], tokens)
    (* SPACES *)
    | (' ' | '\r' | '\t') :: rest -> _scan_char rest tokens
    | '\n' :: rest -> (rest, tokens)
    (* SINGLE CHARACTERs *)
    | '(' :: rest -> _scan_char rest (new_token LEFT_PAREN [ '(' ] :: tokens)
    | ')' :: rest -> _scan_char rest (new_token RIGHT_PAREN [ ')' ] :: tokens)
    | '[' :: rest -> _scan_char rest (new_token LEFT_BRACE [ '[' ] :: tokens)
    | ']' :: rest -> _scan_char rest (new_token RIGHT_BRACE [ ']' ] :: tokens)
    | ',' :: rest -> _scan_char rest (new_token COMMA [ ',' ] :: tokens)
    | '.' :: rest -> _scan_char rest (new_token DOT [ '.' ] :: tokens)
    | '-' :: rest -> _scan_char rest (new_token MINUS [ '-' ] :: tokens)
    | '+' :: rest -> _scan_char rest (new_token PLUS [ '+' ] :: tokens)
    | ';' :: rest -> _scan_char rest (new_token SEMICOLON [ ';' ] :: tokens)
    | '/' :: rest -> _scan_char rest (new_token SLASH [ '/' ] :: tokens)
    | '*' :: rest -> _scan_char rest (new_token STAR [ '*' ] :: tokens)
    (* MULTI CHARACTER SYMBOLS *)
    | '!' :: '=' :: rest ->
        _scan_char rest (new_token BANG_EQUAL [ '!'; '=' ] :: tokens)
    | '=' :: '=' :: rest ->
        _scan_char rest (new_token EQUAL_EQUAL [ '='; '=' ] :: tokens)
    | '>' :: '=' :: rest ->
        _scan_char rest (new_token GREATER_EQUAL [ '>'; '=' ] :: tokens)
    | '<' :: '=' :: rest ->
        _scan_char rest (new_token LESS_EQUAL [ '<'; '=' ] :: tokens)
    (* AMBIGUOUS SINGLE CHARACTER *)
    | '!' :: rest -> _scan_char rest (new_token BANG [ '!' ] :: tokens)
    | '=' :: rest -> _scan_char rest (new_token EQUAL [ '=' ] :: tokens)
    | '>' :: rest -> _scan_char rest (new_token GREATER [ '>' ] :: tokens)
    | '<' :: rest -> _scan_char rest (new_token LESS [ '<' ] :: tokens)
    (* QUOTES *)
    | '"' :: rest ->
        let literal, rest2 = peek_quote [] rest in
        _scan_char rest2 (new_token STRING literal :: tokens)
    (* NUMBER/STRING CHARACTERS *)
    | other :: rest ->
        if is_alpha other then
          let literal, rest2 = peek_alpha [ other ] rest in
          match literal with
          (* KEYWORDS *)
          | [ 'a'; 'n'; 'd' ] ->
              _scan_char rest2 (new_token AND [ 'a'; 'n'; 'd' ] :: tokens)
          | [ 'c'; 'l'; 'a'; 's'; 's' ] ->
              _scan_char rest2
                (new_token CLASS [ 'c'; 'l'; 'a'; 's'; 's' ] :: tokens)
          | [ 'e'; 'l'; 's'; 'e' ] ->
              _scan_char rest2 (new_token ELSE [ 'e'; 'l'; 's'; 'e' ] :: tokens)
          | [ 'f'; 'a'; 'l'; 's'; 'e' ] ->
              _scan_char rest2
                (new_token FALSE [ 'f'; 'a'; 'l'; 's'; 'e' ] :: tokens)
          | [ 'f'; 'o'; 'r' ] ->
              _scan_char rest2 (new_token FOR [ 'f'; 'o'; 'r' ] :: tokens)
          | [ 'f'; 'u'; 'n' ] ->
              _scan_char rest2 (new_token FUN [ 'f'; 'u'; 'n' ] :: tokens)
          | [ 'i'; 'f' ] ->
              _scan_char rest2 (new_token IF [ 'i'; 'f' ] :: tokens)
          | [ 'n'; 'i'; 'l' ] ->
              _scan_char rest2 (new_token NIL [ 'n'; 'i'; 'l' ] :: tokens)
          | [ 'o'; 'r' ] ->
              _scan_char rest2 (new_token OR [ 'o'; 'r' ] :: tokens)
          | [ 'p'; 'r'; 'i'; 'n'; 't' ] ->
              _scan_char rest2
                (new_token PRINT [ 'p'; 'r'; 'i'; 'n'; 't' ] :: tokens)
          | [ 'r'; 'e'; 't'; 'u'; 'r'; 'n' ] ->
              _scan_char rest2
                (new_token RETURN [ 'r'; 'e'; 't'; 'u'; 'r'; 'n' ] :: tokens)
          | [ 's'; 'u'; 'p'; 'e'; 'r' ] ->
              _scan_char rest2
                (new_token SUPER [ 's'; 'u'; 'p'; 'e'; 'r' ] :: tokens)
          | [ 't'; 'h'; 'i'; 's' ] ->
              _scan_char rest2 (new_token THIS [ 't'; 'h'; 'i'; 's' ] :: tokens)
          | [ 't'; 'r'; 'u'; 'e' ] ->
              _scan_char rest2 (new_token TRUE [ 't'; 'r'; 'u'; 'e' ] :: tokens)
          | [ 'v'; 'a'; 'r' ] ->
              _scan_char rest2 (new_token VAR [ 'v'; 'a'; 'r' ] :: tokens)
          | [ 'w'; 'h'; 'i'; 'l'; 'e' ] ->
              _scan_char rest2
                (new_token WHILE [ 'w'; 'h'; 'i'; 'l'; 'e' ] :: tokens)
          | _ -> _scan_char rest2 (new_token IDENTIFIER literal :: tokens)
        else if is_numeric other then
          let literal, rest2 = peek_numeric [ other ] rest false in
          _scan_char rest2 (new_token NUMBER literal :: tokens) (* UNKNOWN *)
        else
          let () = log other in
          _scan_char rest tokens
  in

  scan_char 1 text tokens_before_line

let rec _scan (text : char list) (line_number : int) (t : Token.t list) :
    char list * int * Token.t list =
  let rest, tokens = scan_line text line_number t in
  match rest with
  | [] -> ([], line_number, tokens)
  | _ -> _scan rest (line_number + 1) tokens

let scan (text : string) : Token.t list =
  let parsed_text = String.to_seq text |> List.of_seq in
  let _, line_number, tokens = _scan parsed_text 1 [] in
  let eof_token =
    { Token.kind = Token.EOF; line_number; column_number = 0; literal = None }
  in
  List.rev (eof_token :: tokens)

(* UTIL *)
let print_tokens (tokens : Token.t list) =
  List.iter (fun tok -> Token.show tok |> print_endline) tokens

(* Read entire file as a single string *)
let read_file_as_string (filename : string) : string =
  In_channel.with_open_bin filename In_channel.input_all

let bar = "----------------------------------------------------------"

(* Scan tokens from file *)
let () =
  let source =
    read_file_as_string "/Users/miles/personal/lox_ocaml/test/lox/test.lox"
  in
  print_endline source;
  print_endline bar;
  let tokens = scan source in
  print_endline bar;
  print_tokens tokens

(* Separator for manual test *)

(* I know this is ugly, but it seemed like adding helpers would incur a cost. Associative lists and hashmaps both have a penalty over pattern matching *)
(* Unlike haskell, that treats strings as list of chars, chars in ocaml seem harder to deal with *)
