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
      | (' ' | '\r' | '\t') :: rest2 -> (List.rev literal, rest2)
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
    (* MULTI CHARACTER *)
    | '=' :: '=' :: rest ->
        _scan_char rest (new_token EQUAL_EQUAL [ '='; '=' ] :: tokens)
    (* AMBIGUOUS SINGLE CHARACTER *)
    | '=' :: rest -> _scan_char rest (new_token EQUAL [ '=' ] :: tokens)
    (* QUOTES *)
    | '"' :: rest ->
        let literal, rest2 = peek_quote [] rest in
        _scan_char rest2 (new_token STRING literal :: tokens)
    (* NUMBER/STRING CHARACTERS *)
    | other :: rest ->
        if is_alpha other then
          let literal, rest2 = peek_alpha [ other ] rest in
          _scan_char rest2 (new_token IDENTIFIER literal :: tokens)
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

let document = "== ( ( ( \n ( \n\n ( BILLY 1345"
let bar = "----------------------------------------------------------"
let () = print_endline document
let () = print_endline bar
let tokens = scan document
let () = print_endline bar
let () = print_tokens tokens
