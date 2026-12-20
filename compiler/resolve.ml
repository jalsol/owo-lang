open Core
open Ast

type scope = {
  slots : int String.Map.t;
  declarations : String.Set.t;
  global_refs : Source.span String.Map.t;
}

let empty = {
  slots = String.Map.empty;
  declarations = String.Set.empty;
  global_refs = String.Map.empty;
}

let bind scope name =
  if Map.mem scope.slots name then scope
  else { scope with slots = Map.set scope.slots ~key:name ~data:(Map.length scope.slots) }

let declare scope span name =
  if Set.mem scope.declarations name then
    Source.error span (Printf.sprintf "duplicate declaration of %S" name);
  let scope = bind scope name in
  { scope with declarations = Set.add scope.declarations name }

let mark_global scope span name =
  let global_refs =
    if Map.mem scope.global_refs name then scope.global_refs
    else Map.set scope.global_refs ~key:name ~data:span
  in
  { scope with global_refs }

let finalize_function_scope scope =
  Map.iteri scope.global_refs ~f:(fun ~key:name ~data:span ->
      if Set.mem scope.declarations name then
        Source.error span (Printf.sprintf "%S cannot be both local and global" name));
  let slots, _ =
    Map.fold scope.slots ~init:(String.Map.empty, 0)
      ~f:(fun ~key ~data:_ (slots, next) ->
          if Map.mem scope.global_refs key then (slots, next)
          else (Map.set slots ~key ~data:next, next + 1))
  in
  { scope with slots }

let rec statements ~in_function scope body =
  List.fold body ~init:scope ~f:(fun scope stmt ->
      match stmt.node with
      | Declare name -> declare scope stmt.span name
      | Global _ when not in_function ->
          Source.error stmt.span "MR WORLDWIDE is only valid inside a function"
      | Global name -> mark_global scope stmt.span name
      | Assign (Binding name, _) | Input name -> bind scope name
      | For (name, _, body) -> statements ~in_function (bind scope name) body
      | While (_, body) -> statements ~in_function scope body
      | If (_, yes, no) ->
          statements ~in_function (statements ~in_function scope yes) no
      | Switch (_, cases, fallback) ->
          let scope =
            List.fold cases ~init:scope ~f:(fun scope (_, body) ->
                statements ~in_function scope body)
          in
          statements ~in_function scope fallback
      | Return _ when not in_function ->
          Source.error stmt.span "return outside a function"
      | Assign (Element _, _) | Print _ | Invoke _ | Spawn _ | Return _ -> scope)

let builtins = String.Set.of_list ["int"; "chan"; "send"; "recv"; "close"; "mutex"; "lock"; "unlock"]

type function_ = { definition : definition; locals : scope }
type program = { globals : scope; main : stmt list; functions : function_ String.Map.t }

let program items =
  let main, definitions =
    List.partition_map items ~f:(function
        | Statement stmt -> First stmt
        | Function definition -> Second definition)
  in
  let globals = statements ~in_function:false empty main in
  let globals, functions =
    List.fold definitions ~init:(globals, String.Map.empty)
      ~f:(fun (globals, functions) definition ->
        let name = definition.name in
        if Set.mem builtins name.node || Map.mem functions name.node then
          Source.error name.span (Printf.sprintf "duplicate function %S" name.node);
        let parameters =
          List.fold definition.parameters ~init:empty ~f:(fun scope param ->
              declare scope param.span param.node)
        in
        let locals =
          statements ~in_function:true parameters definition.body
          |> finalize_function_scope
        in
        let globals =
          Map.keys locals.global_refs
          |> List.fold ~init:globals ~f:bind
        in
        (globals, Map.set functions ~key:name.node ~data:{ definition; locals }))
  in
  { globals; main; functions }

let slot scope name =
  if Map.mem scope.global_refs name then None
  else Map.find scope.slots name

let size scope = Map.length scope.slots
