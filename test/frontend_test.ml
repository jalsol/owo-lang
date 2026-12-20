open Owo_compiler
open Ast

let parse text = Frontend.parse "test.owo" (Lexing.from_string text)

let expect_error text line column =
  match parse text with
  | _ -> failwith ("parsed invalid source: " ^ text)
  | exception Source.Error (span, _) ->
      let expected = Printf.sprintf "test.owo:%d:%d" line column in
      assert (Source.location span = expected)

let () =
  let lexbuf = Lexing.from_string "OMG\t NO WAY OMG itz OMG NO WAYward" in
  let next = Lexer.lexer lexbuf in
  List.iter
    (fun expected -> assert (fst (next ()) = expected))
    Parser.[DEFAULT; CASE; IDENT "OMG"; IDENT "NO"; IDENT "WAYward"; EOF];
  (match parse "scream\t out  loud \"NVM BUT: hi\"! \towo NVM\t BUT \"\r\n" with
  | [Statement { node = Print { node = Text "NVM BUT: hi"; _ }; _ }] -> ()
  | _ -> failwith "string or comment was tokenized incorrectly");
  (match parse "NVM BUTTS itz 4! owo" with
  | _ -> failwith "invalid syntax accepted"
  | exception Source.Error (span, _) -> assert (Source.location span = "test.owo:1:5"));
  (match parse "scream itz 1! owo loudly itz 2! owo pluzx itz 3! owo" with
  | [Statement { node = Assign (Binding "scream", _); _ };
     Statement { node = Assign (Binding "loudly", _); _ };
     Statement { node = Assign (Binding "pluzx", _); _ }] -> ()
  | _ -> failwith "an identifier was split as a keyword");
  expect_error "scream out loudly 1! owo" 1 8;
  expect_error "scream out\nloud 1! owo" 1 8;
  expect_error "scream out loud \"x\"! owox" 1 20;
  expect_error "scream out loud \"missing\n" 1 17;
  expect_error "scream out loud \"bad\\q\"! owo" 1 21;
  expect_error "I haz a x itz 2! owo" 1 11;
  expect_error "CALL ME f ()\nIz riu?\nplz\n" 4 1;
  expect_error "x! owo" 1 1;
  expect_error "f() itz 2! owo" 1 1;
  expect_error "YEET x! owo" 1 6;
  expect_error "MR\nWORLDWIDE x! owo" 2 1;
  (match parse "MR itz 1! owo WORLDWIDE itz 2! owo CALL ME f () MR WORLDWIDE x! owo plz" with
  | [Statement { node = Assign (Binding "MR", _); _ };
     Statement { node = Assign (Binding "WORLDWIDE", _); _ };
     Function { body = [{ node = Global "x"; _ }]; _ }] -> ()
  | _ -> failwith "MR WORLDWIDE phrase or standalone identifiers parsed incorrectly");
  (match parse "YEETed itz 1! owo YEET f(1)! owo" with
  | [Statement { node = Assign (Binding "YEETed", _); _ };
     Statement { node = Spawn { node = Call ("f", [_]); _ }; _ }] -> ()
  | _ -> failwith "YEET keyword or YEETed identifier parsed incorrectly");
  match parse {|
CALL ME f (x, y)
Iz x?
  HERE'S UR y! owo
     aww nooo, then
WUT????? y
  OMG itz 2 scream out loud "two"! owo
  OMG NO WAY GIMME x! owo
plz
plz
plz
aaa im looping for x in [1., -.5, +2]
  im in a loop omg while phake
 f(x, {"a": [2]}["a"][0])! owo
plz
plz
I haz a answer! owo
answer itz 8 minuz 2 pluz 3 muwipwy 2 less than 20! owo
|} with
  | [Function { parameters = [_; _]; body = [{ node = If (_, [_], [_]); _ }]; _ };
     Statement { node = For
       (_, { node = Array [{ node = Decimal "1."; _ }; { node = Decimal "-.5"; _ };
                           { node = Integer "+2"; _ }]; _ },
        [{ node = While (_, [{ node = Invoke { node = Call ("f", [_; _]); _ }; _ }]); _ }]); _ };
     Statement { node = Declare "answer"; _ };
     Statement { node = Assign (Binding "answer",
       { node = Binary ({ node = Less; _ },
         { node = Binary ({ node = Add; _ },
           { node = Binary ({ node = Subtract; _ }, _, _); _ },
           { node = Binary ({ node = Multiply; _ }, _, _); _ }); _ }, _); _ }); _ }] -> ()
  | _ -> failwith "wrong nesting or precedence"
