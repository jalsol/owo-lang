open Core

module Container_id = Unique_id.Int63 ()

module Container_pair = struct
  type t = Container_id.t * Container_id.t [@@deriving compare, hash, sexp_of]
end

type value =
  | Integer of Z.t
  | Decimal of float
  | Text of string
  | Boolean of bool
  | Array of Container_id.t * value array
  | Object of Container_id.t * value String.Table.t
  | None_value
  | Unbound

exception Error of string * string
exception Return of value

let fail location message = raise (Error (location, message))

let run main =
  try main () with
  | Error (location, message) ->
      Printf.eprintf "%s: %s\n" location message;
      exit 1

let integer text = Integer (Z.of_string text)
let decimal text = Decimal (Float.of_string text)

let truth = function
  | Boolean value -> value
  | Integer value -> not (Z.equal value Z.zero)
  | Decimal value -> Float.(value <> 0.)
  | Text value -> not (String.is_empty value)
  | Array (_, values) -> Array.length values <> 0
  | Object (_, fields) -> Hashtbl.length fields <> 0
  | None_value | Unbound -> false

let number = function
  | Integer value -> Some (`Integer value)
  | Boolean value -> Some (`Integer (if value then Z.one else Z.zero))
  | Decimal value -> Some (`Decimal value)
  | _ -> None

let as_float = function
  | `Integer value -> Z.to_float value
  | `Decimal value -> value

let compare_integer_float integer decimal =
  if Float.is_nan decimal then None
  else if Float.equal decimal Float.infinity then Some (-1)
  else if Float.equal decimal Float.neg_infinity then Some 1
  else
    let floor = Float.round_down decimal in
    let order = Z.compare integer (Z.of_float floor) in
    Some (if order = 0 && Float.(decimal <> floor) then -1 else order)

let compare_numbers left right =
  match left, right with
  | `Integer left, `Integer right -> Some (Z.compare left right)
  | `Integer left, `Decimal right -> compare_integer_float left right
  | `Decimal left, `Integer right -> Option.map (compare_integer_float right left) ~f:Int.neg
  | `Decimal left, `Decimal right ->
      if Float.is_nan left || Float.is_nan right then None
      else Some (Float.compare left right)

let equal left right =
  let visited = lazy (Hash_set.create (module Container_pair)) in
  let visit left right compare_elements =
    let visited = Lazy.force visited in
    let pair = (left, right) in
    if Hash_set.mem visited pair then true
    else (
      Hash_set.add visited pair;
      compare_elements ())
  in
  let rec compare left right =
    match left, right with
    | Text a, Text b -> String.equal a b
    | None_value, None_value -> true
    | Array (left_id, a), Array (right_id, b) ->
        Array.length a = Array.length b
        && visit left_id right_id (fun () -> Array.for_all2_exn a b ~f:compare)
    | Object (left_id, a), Object (right_id, b) ->
        Hashtbl.length a = Hashtbl.length b
        && visit left_id right_id (fun () ->
               Hashtbl.for_alli a ~f:(fun ~key ~data ->
                   Option.exists (Hashtbl.find b key) ~f:(compare data)))
    | _ ->
        match number left, number right with
        | Some a, Some b ->
            Option.exists (compare_numbers a b) ~f:(Int.equal 0)
        | _ -> false
  in
  compare left right

let less location left right =
  match left, right with
  | Text a, Text b -> Boolean (String.compare a b < 0)
  | _ ->
      match number left, number right with
      | Some a, Some b ->
          Boolean (Option.exists (compare_numbers a b) ~f:(fun order -> order < 0))
      | _ -> fail location "incompatible operands for less than"

let arithmetic location operator integers decimals left right =
  match number left, number right with
  | Some (`Integer a), Some (`Integer b) -> Integer (integers a b)
  | Some a, Some b -> Decimal (decimals (as_float a) (as_float b))
  | _ -> fail location ("incompatible operands for " ^ operator)

let add location left right =
  match left, right with
  | Text a, Text b ->
      if String.length a > Stdlib.Sys.max_string_length - String.length b then
        fail location "concatenated string is too large";
      Text (a ^ b)
  | _ -> arithmetic location "pluz" Z.add ( +. ) left right

let subtract location left right = arithmetic location "minuz" Z.sub ( -. ) left right

let repeat location text count =
  let length = String.length text in
  if length = 0 || Z.sign count <= 0 then Text ""
  else if Z.compare count (Z.of_int (Stdlib.Sys.max_string_length / length)) > 0 then
    fail location "repeated string is too large"
  else
    let count = Z.to_int count in
    let result = Bytes.create (count * length) in
    for index = 0 to count - 1 do
      Bytes.From_string.blit ~src:text ~src_pos:0 ~dst:result ~dst_pos:(index * length) ~len:length
    done;
    Text (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:result)

let multiply location left right =
  match left, right with
  | Text text, count | count, Text text ->
      (match number count with
      | Some (`Integer count) -> repeat location text count
      | _ -> fail location "incompatible operands for muwipwy")
  | _ -> arithmetic location "muwipwy" Z.mul ( *. ) left right

let divide location left right =
  match number left, number right with
  | Some _, Some (`Integer value) when Z.equal value Z.zero ->
      fail location "division by zero"
  | Some _, Some (`Decimal value) when Float.equal value 0. ->
      fail location "division by zero"
  | Some (`Integer a), Some (`Integer b) -> Decimal (Q.to_float (Q.make a b))
  | Some a, Some b -> Decimal (as_float a /. as_float b)
  | _ -> fail location "incompatible operands for dividid"

let array_of values = Array (Container_id.create (), values)

let object_of entries =
  let fields = String.Table.create ~size:(Array.length entries) () in
  Array.iter entries ~f:(fun (key, data) -> Hashtbl.set fields ~key ~data);
  Object (Container_id.create (), fields)

let array_index location values = function
  | Integer index ->
      let length = Z.of_int (Array.length values) in
      let index = if Z.sign index < 0 then Z.add index length else index in
      if Z.sign index < 0 || Z.compare index length >= 0 then
        fail location "array index out of range";
      Z.to_int index
  | _ -> fail location "array index must be an integer"

let get location container key =
  match container, key with
  | Array (_, values), key -> values.(array_index location values key)
  | Object (_, fields), Text key ->
      (match Hashtbl.find fields key with
      | Some value -> value
      | None -> fail location (Printf.sprintf "object has no key %S" key))
  | Object _, _ -> fail location "object key must be text"
  | _ -> fail location "only arrays and objects can be indexed"

let set location container key value =
  match container, key with
  | Array (_, values), key -> values.(array_index location values key) <- value
  | Object (_, fields), Text key -> Hashtbl.set fields ~key ~data:value
  | Object _, _ -> fail location "object key must be text"
  | _ -> fail location "only arrays and objects can be indexed"

let elements location = function
  | Array (_, values) -> values
  | _ -> fail location "for loop requires an array"

let decimal_text value =
  if Float.is_nan value then "nan"
  else if Float.equal value Float.infinity then "inf"
  else if Float.equal value Float.neg_infinity then "-inf"
  else
    let rec round_trip precision =
      let text = Printf.sprintf "%.*g" precision value in
      if precision = 17 || Float.equal (Float.of_string text) value then (precision, text)
      else round_trip (precision + 1)
    in
    let precision, text = round_trip 1 in
    let fixed text = if String.contains text '.' then text else text ^ ".0" in
    match String.index text 'e' with
    | None -> fixed text
    | Some index ->
        let exponent = Int.of_string (String.drop_prefix text (index + 1)) in
        if exponent >= -4 && exponent < 16 then
          fixed (Printf.sprintf "%.*f" (max 0 (precision - exponent - 1)) value)
        else text

let format value =
  let buffer = Buffer.create 64 in
  let add = Buffer.add_string buffer in
  let container active id opening closing contents =
    if Set.mem active id then add (opening ^ "..." ^ closing)
    else (
      add opening;
      contents (Set.add active id);
      add closing)
  in
  let rec write active nested value =
    match value with
    | Integer number -> add (Z.to_string number)
    | Decimal number -> add (decimal_text number)
    | Text text -> if nested then Printf.bprintf buffer "%S" text else add text
    | Boolean true -> add "riu"
    | Boolean false -> add "phake"
    | None_value -> add "None"
    | Unbound -> assert false
    | Array (id, values) ->
        container active id "[" "]" (fun active ->
            Array.iteri values ~f:(fun index value ->
                if index > 0 then add ", ";
                write active true value))
    | Object (id, fields) ->
        container active id "{" "}" (fun active ->
            Hashtbl.to_alist fields
            |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
            |> List.iteri ~f:(fun index (key, value) ->
                   if index > 0 then add ", ";
                   Printf.bprintf buffer "%S: " key;
                   write active true value))
  in
  write Container_id.Set.empty false value;
  Buffer.contents buffer

let output location value =
  try
    Out_channel.output_lines Out_channel.stdout [format value];
    Out_channel.flush Out_channel.stdout
  with Sys_error message -> fail location message

let frame size = Array.create ~len:size Unbound

let read location name is_local value =
  match value with
  | Unbound ->
      let scope = if is_local then "local " else "" in
      fail location (Printf.sprintf "uninitialized %sname %S" scope name)
  | value -> value

let check_arity location name expected arguments =
  let actual = Array.length arguments in
  if actual <> expected then
    fail location (Printf.sprintf "%s expects %d arguments, got %d" name expected actual)

let unknown_function location name =
  fail location (Printf.sprintf "unknown function %S" name)

let return value = raise (Return value)

let swallow_lf = ref false

let input location =
  let buffer = Buffer.create 32 in
  let read_char () =
    try In_channel.input_char In_channel.stdin with
    | Sys_error message -> fail location message
  in
  let rec read_line = function
    | Some '\n' -> ()
    | Some '\r' -> swallow_lf := true
    | Some character ->
        Buffer.add_char buffer character;
        read_line (read_char ())
    | None ->
        if Buffer.length buffer = 0 then fail location "end of input"
  in
  (* After CR, consume an optional LF on the next read. *)
  let skip_lf = !swallow_lf in
  swallow_lf := false;
  let first =
    match read_char () with
    | Some '\n' when skip_lf -> read_char ()
    | first -> first
  in
  read_line first;
  Text (Buffer.contents buffer)

let to_integer location = function
  | Text text ->
      let length = String.length text in
      let start = if length > 0 && (Char.equal text.[0] '+' || Char.equal text.[0] '-') then 1 else 0 in
      if start < length && String.for_all (String.drop_prefix text start) ~f:Char.is_digit then
        integer text
      else fail location "int expects a signed decimal integer string"
  | _ -> fail location "int expects a signed decimal integer string"

let builtin_int location arguments =
  check_arity location "int" 1 arguments;
  to_integer location arguments.(0)
