open Base
open Base_quickcheck.Export

module Compiler = Owo_compiler
module R = Owo_runtime
module Quickcheck = Base_quickcheck.Test

let parse text = Compiler.Frontend.parse "example.owo" (Lexing.from_string text)

let report_error text =
  match parse text with
  | _ -> failwith "expected a syntax error"
  | exception Compiler.Source.Error (span, message) ->
      Stdio.printf "%s: %s\n" (Compiler.Source.location span) message

let show value = Stdio.print_endline (R.format value)
let integer = Fn.compose R.integer Int.to_string

let%expect_test "syntax errors identify the OwO source location" =
  report_error "Iz riu?\nscream out loud \"hai\"! owo\n";
  report_error "scream out loud \"bad\\q\"! owo";
  [%expect {|
    example.owo:3:1: unexpected end of input
    example.owo:1:21: invalid string escape
    |}]

let%expect_test "float display preserves decimal types and round-trip precision" =
  let show_quotient a b = show (R.divide "quotient" (integer a) (integer b)) in
  show_quotient 10 1;
  show_quotient 240 2;
  show (R.decimal "-0.0");
  show (R.decimal "1.2345678901234567");
  let huge = R.integer ("1" ^ String.make 400 '0') in
  show (R.divide "quotient" huge huge);
  [%expect {|
    10.0
    120.0
    -0.0
    1.2345678901234567
    1.0
    |}]

let%expect_test "cycles that pass through objects and arrays" =
  let make () =
    let object_ = R.object_of [||] in
    let array = R.array_of [| object_ |] in
    R.set "back reference" object_ (R.Text "back") array;
    R.set "value" object_ (R.Text "value") (integer 1);
    (array, object_)
  in
  let left, _ = make () in
  let right, object_ = make () in
  show (R.Boolean (R.equal left right));
  show left;
  R.set "value" object_ (R.Text "value") (integer 2);
  show (R.Boolean (R.equal left right));
  [%expect {|
    riu
    [{"back": [...], "value": 1}]
    phake
    |}]

module Literal_text = struct
  type t = string [@@deriving quickcheck, sexp_of]
end

let quote text =
  let escaped =
    String.concat_map text ~f:(function
        | '\\' -> "\\\\"
        | '"' -> "\\\""
        | '\n' -> "\\n"
        | '\r' -> "\\r"
        | '\t' -> "\\t"
        | char -> String.of_char char)
  in
  "\"" ^ escaped ^ "\""

let config = { Quickcheck.default_config with test_count = 500 }

let%test_unit "quoted texts survive lexing with a trailing line comment" =
  Quickcheck.run_exn ~config
    ~examples:[""; "NVM BUT"; "line\r\n\"quoted\"\\\t"]
    (module Literal_text) ~f:(fun text ->
      let source = "scream\t out  loud " ^ quote text ^ "! owo NVM BUT comment" in
      match parse source with
      | [Statement { node = Print { node = Text actual; _ }; _ }] ->
          [%test_result: string] actual ~expect:text
      | ast -> raise_s [%message "Expected a text print" (ast : Compiler.Ast.item list)])

module Int_values = struct
  type t = int * int list [@@deriving quickcheck, sexp_of]
end

let%test_unit "negative array indices address the same elements after an alias write" =
  Quickcheck.run_exn ~config (module Int_values) ~f:(fun (first, rest) ->
      let values = Array.of_list_map (first :: rest) ~f:integer in
      let array = R.array_of values in
      let alias = R.object_of [| ("items", array) |] in
      let array_from_alias = R.get "lookup" alias (R.Text "items") in
      Array.iteri values ~f:(fun index value ->
          let negative = integer (index - Array.length values) in
          assert (R.equal value (R.get "negative lookup" array negative));
          R.set "alias write" array_from_alias negative R.None_value;
          assert (R.equal R.None_value (R.get "positive lookup" array (integer index)))))

let%test_unit "object equality and formatting are independent of insertion order" =
  Quickcheck.run_exn ~config (module Int_values) ~f:(fun (first, rest) ->
      let entries = List.mapi (first :: rest) ~f:(fun index value ->
          (Int.to_string index, integer value)) in
      let left = R.object_of (Array.of_list entries) in
      let right = R.object_of (Array.of_list (List.rev entries)) in
      assert (R.equal left right);
      [%test_result: string] (R.format left) ~expect:(R.format right);
      R.set "write" right (R.Text "extra") R.None_value;
      assert (not (R.equal left right)))

let%expect_test "AST structure records precedence, calls, and indexed assignment" =
  let source = {|
CALL ME sum (x, y)
    HERE'S UR x pluz y muwipwy 2! owo
plz
items itz [{total: 0}]! owo
items[0]["total"] itz sum(3, 4)! owo
|} in
  let ast = List.map (parse source) ~f:Compiler.Ast.sexp_of_item in
  Stdio.print_endline (Sexplib.Sexp.to_string_hum (Sexp.List ast));
  [%expect {|
    ((Function
      ((name sum) (parameters (x y))
       (body
        ((Return (Binary Add (Name x) (Binary Multiply (Name y) (Integer 2))))))))
     (Statement
      (Assign (Binding items) (Array ((Object ((total (Integer 0))))))))
     (Statement
      (Assign (Element (Index (Name items) (Integer 0)) (Text total))
       (Call sum ((Integer 3) (Integer 4))))))
    |}]
