open Core
open Ast

type scope = { slots : int String.Map.t; declarations : String.Set.t }

let empty = { slots = String.Map.empty; declarations = String.Set.empty }

let bind scope name =
  if Map.mem scope.slots name then scope
  else { scope with slots = Map.set scope.slots ~key:name ~data:(Map.length scope.slots) }

let declare scope span name =
  if Set.mem scope.declarations name then
    Source.error span (Printf.sprintf "duplicate declaration of %S" name);
  let scope = bind scope name in
  { scope with declarations = Set.add scope.declarations name }

let rec statements ~in_function scope body =
  List.fold body ~init:scope ~f:(fun scope stmt ->
      match stmt.node with
      | Declare name -> declare scope stmt.span name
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
      | Assign (Element _, _) | Print _ | Invoke _ | Return _ -> scope)

type function_ = { definition : definition; locals : scope }
type program = { globals : scope; main : stmt list; functions : function_ String.Map.t }

let program items =
  let main, definitions =
    List.partition_map items ~f:(function
        | Statement stmt -> First stmt
        | Function definition -> Second definition)
  in
  let globals = statements ~in_function:false empty main in
  let functions =
    List.fold definitions ~init:String.Map.empty ~f:(fun functions definition ->
        let name = definition.name in
        if String.equal name.node "int" || Map.mem functions name.node then
          Source.error name.span (Printf.sprintf "duplicate function %S" name.node);
        let parameters =
          List.fold definition.parameters ~init:empty ~f:(fun scope param ->
              declare scope param.span param.node)
        in
        let locals = statements ~in_function:true parameters definition.body in
        Map.set functions ~key:name.node ~data:{ definition; locals })
  in
  { globals; main; functions }

let slot scope name = Map.find scope.slots name
let size scope = Map.length scope.slots
