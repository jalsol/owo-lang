type span = { start : Lexing.position; stop : Lexing.position }

exception Error of span * string

let span start stop = { start; stop }
let current lexbuf = span (Lexing.lexeme_start_p lexbuf) (Lexing.lexeme_end_p lexbuf)
let error span message = raise (Error (span, message))

let location span =
  let pos = span.start in
  Printf.sprintf "%s:%d:%d" pos.pos_fname pos.pos_lnum
    (pos.pos_cnum - pos.pos_bol + 1)
