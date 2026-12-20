{
open Core
open Parser

type raw = Word of string | Symbol of string | Token of Parser.token
type lexeme = { raw : raw; span : Source.span }

(* Each entry starts with a complete raw token. Phrase matching can look ahead
   without consuming the first token of the next statement. *)
let phrases = function
  | "I" -> [(["haz"; "a"], DECLARE)]
  | "!" -> [(["owo"], END)]
  | "scream" -> [(["out"; "loud"], PRINT)]
  | "less" -> [(["than"], LESS)]
  | "literally" -> [(["same"; "fr"; "fr"], EQUAL)]
  | "aww" -> [(["nooo"; ","; "then"], ELSE)]
  | "im" -> [(["in"; "a"; "loop"; "omg"; "while"], WHILE)]
  | "aaa" -> [(["im"; "looping"; "for"], FOR)]
  | "CALL" -> [(["ME"], FUNCTION)]
  | "MR" -> [(["WORLDWIDE"], GLOBAL)]
  | "HERE'S" -> [(["UR"], RETURN)]
  | "OMG" -> [(["NO"; "WAY"], DEFAULT); (["itz"], CASE)]
  | _ -> []

let single span = function
  | Word "itz" -> ITZ
  | Word "plz" -> PLZ
  | Word "Iz" -> IF
  | Word "in" -> IN
  | Word "GIMME" -> INPUT
  | Word "YEET" -> SPAWN
  | Word "riu" -> TRUE
  | Word "phake" -> FALSE
  | Word "pluz" -> PLUS
  | Word "minuz" -> MINUS
  | Word "muwipwy" -> MULTIPLY
  | Word "dividid" -> DIVIDE
  | Word name when not (String.contains name '\'') -> IDENT name
  | Symbol "," -> COMMA
  | Token token -> token
  | Word text | Symbol text ->
      Source.error span (Printf.sprintf "unexpected token %S" text)
}

let digit = ['0'-'9']
let sign = ['+' '-']?
let letter = ['a'-'z' 'A'-'Z' '_']
let tail = letter | digit
let eol = "\r\n" | '\n' | '\r'

rule scan = parse
  | [' ' '\t']+ { scan lexbuf }
  | eol { Lexing.new_line lexbuf; scan lexbuf }
  | sign (digit+ '.' digit* | '.' digit+) as value { Token (DECIMAL value) }
  | sign digit+ as value { Token (INTEGER value) }
  | (letter tail* | "HERE'S" tail*) as word { Word word }
  | ('!' | ',') as symbol { Symbol (String.make 1 symbol) }
  | "WUT?????" { Token SWITCH }
  | '?' { Token QUESTION }
  | '(' { Token LPAREN }
  | ')' { Token RPAREN }
  | '[' { Token LBRACKET }
  | ']' { Token RBRACKET }
  | '{' { Token LBRACE }
  | '}' { Token RBRACE }
  | ':' { Token COLON }
  | '"' {
      let opening = Lexing.lexeme_start_p lexbuf in
      let text = string opening (Buffer.create 32) lexbuf in
      lexbuf.lex_start_p <- opening;
      Token (STRING text)
    }
  | eof { Token EOF }
  | _ as c { Symbol (String.make 1 c) }

and string opening buffer = parse
  | '"' { Buffer.contents buffer }
  | '\\' (['"' '\\' 'n' 'r' 't'] as escaped) {
      let char = match escaped with 'n' -> '\n' | 'r' -> '\r' | 't' -> '\t' | c -> c in
      Buffer.add_char buffer char;
      string opening buffer lexbuf
    }
  | [^ '"' '\\' '\r' '\n']+ as text {
      Buffer.add_string buffer text;
      string opening buffer lexbuf
    }
  | '\\' [^ '\r' '\n'] {
      Source.error (Source.current lexbuf) "invalid string escape"
    }
  | eol | eof | '\\' {
      Source.error (Source.span opening (Lexing.lexeme_end_p lexbuf)) "unterminated string"
    }

and comment = parse
  | [^ '\r' '\n']* { () }

{
let lexer lexbuf =
  let pending = ref [] in
  let scanner_position = ref lexbuf.Lexing.lex_curr_p in
  let take () =
    match !pending with
    | token :: rest -> pending := rest; token
    | [] ->
        lexbuf.lex_curr_p <- !scanner_position;
        let raw = scan lexbuf in
        scanner_position := lexbuf.lex_curr_p;
        { raw; span = Source.current lexbuf }
  in
  let rec phrase stop consumed = function
    | [] -> Some stop
    | word :: rest ->
        let token = take () in
        match token.raw with
        | (Word text | Symbol text)
          when String.equal text word && token.span.start.pos_lnum = stop.Lexing.pos_lnum ->
            phrase token.span.stop (token :: consumed) rest
        | _ ->
            pending := List.rev_append (token :: consumed) !pending;
            None
  in
  let rec next () =
    let first = take () in
    match first.raw with
    | Word "NVM" when Option.is_some (phrase first.span.stop [] ["BUT"]) ->
        lexbuf.lex_curr_p <- !scanner_position;
        comment lexbuf;
        scanner_position := lexbuf.lex_curr_p;
        next ()
    | Word word | Symbol word ->
        (match List.find_map (phrases word) ~f:(fun (words, token) ->
             Option.map (phrase first.span.stop [] words) ~f:(fun stop ->
                 (token, Source.span first.span.start stop))) with
         | Some matched -> matched
         | None -> (single first.span first.raw, first.span))
    | Token token -> (token, first.span)
  in
  next
}
