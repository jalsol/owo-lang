open Core
open Ast

type context = {
  program : Resolve.program;
  locals : Resolve.scope option;
  buffer : Buffer.t;
  counter : int ref;
}

let emit context = Printf.bprintf context.buffer
let location = Source.location

let fresh context =
  let index = !(context.counter) in
  incr context.counter;
  "tmp_" ^ string_of_int index

let slot context name =
  match Option.bind context.locals ~f:(fun scope -> Resolve.slot scope name) with
  | Some index -> ("_locals", Some index)
  | None -> ("globals", Resolve.slot context.program.globals name)

let frame_slot = Printf.sprintf "%s.(%d)"

let write_slot context name =
  let frame, index = slot context name in
  frame_slot frame (Option.value_exn index)

let emit_binary context op left right =
  let arithmetic name = emit context "R.%s %S %s %s" name (location op.span) left right in
  match op.node with
  | Add -> arithmetic "add"
  | Subtract -> arithmetic "subtract"
  | Multiply -> arithmetic "multiply"
  | Divide -> arithmetic "divide"
  | Less -> arithmetic "less"
  | Equal -> emit context "R.Boolean (R.equal %s %s)" left right

let emit_call context name span arguments =
  let values = String.concat ~sep:"; " arguments in
  let at = location span in
  if String.equal name "int" then
    emit context "R.builtin_int %S [|%s|]" at values
  else if Map.mem context.program.functions name then
    emit context "fn_%s %S [|%s|]" name at values
  else
    emit context "ignore [|%s|]; R.unknown_function %S %S" values at name

let rec expression context expr =
  let scoped write =
    emit context "(";
    write ();
    emit context ")"
  in
  match expr.node with
  | Integer value -> emit context "R.integer %S" value
  | Decimal value -> emit context "R.decimal %S" value
  | Text value -> emit context "R.Text %S" value
  | Boolean value -> emit context "R.Boolean %b" value
  | Name name ->
      let frame, index = slot context name in
      let value = Option.value_map index ~default:"R.Unbound" ~f:(frame_slot frame) in
      emit context "R.read %S %S %b %s" (location expr.span) name
        (String.equal frame "_locals") value
  | Array values ->
      scoped (fun () ->
          let values = List.map values ~f:(bind_expression context) in
          emit context "R.array_of [|%s|]" (String.concat ~sep:"; " values))
  | Object fields ->
      scoped (fun () ->
          let fields = List.map fields ~f:(fun (key, value) ->
              let value = bind_expression context value in
              Printf.sprintf "(%S, %s)" key value) in
          emit context "R.object_of [|%s|]" (String.concat ~sep:"; " fields))
  | Index (container, key) ->
      scoped (fun () ->
          let container = bind_expression context container in
          let key = bind_expression context key in
          emit context "R.get %S %s %s" (location expr.span) container key)
  | Binary (op, left, right) ->
      scoped (fun () ->
          let left = bind_expression context left in
          let right = bind_expression context right in
          emit_binary context op left right)
  | Call (name, arguments) ->
      scoped (fun () ->
          let arguments = List.map arguments ~f:(bind_expression context) in
          emit_call context name expr.span arguments)

and bind_expression context expr =
  let name = fresh context in
  emit context "let %s = " name;
  expression context expr;
  emit context " in\n";
  name

let rec statements context body =
  List.iter body ~f:(statement context);
  emit context "()\n"

and statement context stmt =
  let at = location stmt.span in
  match stmt.node with
  | Declare _ -> ()
  | Assign (Binding name, value) ->
      emit context "%s <- (" (write_slot context name);
      expression context value;
      emit context ");\n"
  | Assign (Element (container, key), value) ->
      emit context "(\n";
      (* Assignment evaluates its right side before the target, as in Python. *)
      let value = bind_expression context value in
      let container = bind_expression context container in
      let key = bind_expression context key in
      emit context "R.set %S %s %s %s);\n" at container key value
  | Print value ->
      emit context "R.output %S (" at;
      expression context value;
      emit context ");\n"
  | Input name -> emit context "%s <- R.input %S;\n" (write_slot context name) at
  | Invoke call ->
      emit context "ignore (";
      expression context call;
      emit context ");\n"
  | Return value ->
      emit context "(R.return (";
      expression context value;
      emit context ") : unit);\n"
  | If (condition, yes, no) ->
      emit context "(if R.truth (";
      expression context condition;
      emit context ") then (\n";
      statements context yes;
      emit context ") else (\n";
      statements context no;
      emit context "));\n"
  | While (condition, body) ->
      emit context "while R.truth (";
      expression context condition;
      emit context ") do\n";
      statements context body;
      emit context "done;\n"
  | For (name, values, body) ->
      emit context "Array.iter (fun element ->\n%s <- element;\n"
        (write_slot context name);
      statements context body;
      emit context ") (R.elements %S (" (location values.span);
      expression context values;
      emit context "));\n"
  | Switch (subject, cases, fallback) ->
      emit context "(\n";
      let subject = bind_expression context subject in
      List.iter cases ~f:(fun (value, body) ->
          emit context "if R.equal %s (" subject;
          expression context value;
          emit context ") then (\n";
          statements context body;
          emit context ") else\n");
      emit context "(\n";
      statements context fallback;
      emit context "));\n"

let function_definition context keyword function_ =
  let definition = function_.Resolve.definition in
  let context = { context with locals = Some function_.locals } in
  emit context "%s fn_%s call_location arguments =\n" keyword definition.name.node;
  emit context "R.check_arity call_location %S %d arguments;\n"
    definition.name.node (List.length definition.parameters);
  emit context "let _locals = R.frame %d in\n" (Resolve.size function_.locals);
  List.iteri definition.parameters ~f:(fun index parameter ->
      emit context "%s <- arguments.(%d);\n" (write_slot context parameter.node) index);
  emit context "try\n";
  List.iter definition.body ~f:(statement context);
  emit context "R.None_value\nwith R.Return value -> value\n"

let program items =
  let program = Resolve.program items in
  let context = { program; locals = None; buffer = Buffer.create 1024; counter = ref 0 } in
  emit context "module R = Owo_runtime\nlet globals = R.frame %d\n"
    (Resolve.size program.globals);
  Map.data program.functions
  |> List.iteri ~f:(fun index function_ ->
         function_definition context (if index = 0 then "let rec" else "and") function_);
  emit context "let () = R.run (fun () ->\n";
  statements context program.main;
  emit context ")\n";
  Buffer.contents context.buffer
