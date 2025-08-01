open Lox_ocaml.Token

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
  let tokens = Lox_ocaml.Scanner.scan source in
  print_endline bar;
  print_tokens tokens

(* Separator for manual test *)

(* I know this is ugly, but it seemed like adding helpers would incur a cost. Associative lists and hashmaps both have a penalty over pattern matching *)
(* Unlike haskell, that treats strings as list of chars, chars in ocaml seem harder to deal with *)
