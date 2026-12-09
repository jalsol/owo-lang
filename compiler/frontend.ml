open Core

let parse file lexbuf =
  Lexing.set_filename lexbuf file;
  let next = Lexer.lexer lexbuf in
  let eof = ref false in
  let token buffer =
    let token, span = next () in
    buffer.Lexing.lex_start_p <- span.Source.start;
    buffer.lex_curr_p <- span.stop;
    eof := (match token with Parser.EOF -> true | _ -> false);
    token
  in
  try Parser.program token lexbuf with
  | Parser.Error ->
      let message = if !eof then "unexpected end of input" else "unexpected token" in
      Source.error (Source.current lexbuf) message
