open Token

let peek (literal : char list) (rest : char list) : char list * char list =
  match rest with
  | ' ' :: rest2 -> (List.rev literal, rest2)
  | [] -> (List.rev literal, [])
  | char :: rest2 -> (char :: literal, rest2)

let identify (literal : char list) : Token.t option = None

let scan_line (text : char list) (line_number : int) (tokens : Token.t list) :
    char list * Token.t list =
  let new_token kind (chars : char list) : Token.t =
    let literal = Some chars in
    { kind; line_number; literal }
  in
  let rec _scan_line (r : char list) (t : Token.t list) =
    match r with
    (* EMPTY LIST *)
    | [] -> ([], t)
    (* SPACES *)
    | ' ' :: rest -> _scan_line rest t
    (* SINGLE CHARACTER *)
    | '(' :: rest ->
        _scan_line rest (new_token LEFT_PAREN [ '(' ] :: t)
        (* MULTI CHARACTER *)
    | '=' :: '=' :: rest ->
        _scan_line rest (new_token EQUAL_EQUAL [ '='; '=' ] :: t)
        (* AMBIGUOUS SINGLE CHARACTER *)
    | '=' :: rest -> _scan_line rest (new_token EQUAL [ '=' ] :: t)
    (* UNKNOWN CHARACTERS *)
    | other :: rest -> (
        let rest2, literal = peek [ other ] rest in
        let token = identify literal in
        match token with
        | Some tt -> _scan_line rest2 (tt :: t)
        | _ -> failwith "Unknown character")
  in

  _scan_line text tokens

let rec _scan (text : char list) (line_number : int) (tokens : Token.t list) :
    char list * int * Token.t list =
  let rest, line_tokens = scan_line text line_number tokens in
  let all_tokens = List.rev_append line_tokens tokens in
  match rest with
  | [] -> ([], line_number, all_tokens)
  | _ -> _scan rest (line_number + 1) all_tokens

let scan (text : string) : Token.t list =
  let parsed_text = String.to_seq text |> List.of_seq in
  let _, line_number, tokens = _scan parsed_text 1 [] in
  let eof_token = { Token.kind = Token.EOF; line_number; literal = None } in
  List.rev (eof_token :: tokens)

(* UTIL *)
let print_tokens (tokens : Token.t list) =
  List.iter (fun tok -> Token.show tok |> print_endline) tokens

let document = "== ( ( ("
let () = print_tokens (scan document)
