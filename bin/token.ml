module Token = struct
  (* Token kind (variants for all possible token types) *)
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

  (* Full token: kind + line number + optional literal value *)
  type t = {
    kind : token_kind;
    line_number : int;
    column_number : int;
    literal : char list option;
  }
  [@@deriving show]

  (* Convenience constructor *)
  let make ?literal kind line_number column_number =
    { kind; line_number; literal; column_number }
end
