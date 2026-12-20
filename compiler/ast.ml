open Core

type 'a located = { span : Source.span; node : 'a }

(* Structure snapshots omit locations. The parser tests check locations separately. *)
let sexp_of_located sexp_of_node located = sexp_of_node located.node

let at start stop node = { span = Source.span start stop; node }

type operator = Add | Subtract | Multiply | Divide | Less | Equal
[@@deriving sexp_of]

type expr = expression located
and expression =
  | Integer of string
  | Decimal of string
  | Text of string
  | Boolean of bool
  | Name of string
  | Array of expr list
  | Object of (string * expr) list
  | Index of expr * expr
  | Binary of operator located * expr * expr
  | Call of string * expr list
[@@deriving sexp_of]

type target = Binding of string | Element of expr * expr
[@@deriving sexp_of]

type stmt = statement located
and statement =
  | Declare of string
  | Global of string
  | Assign of target * expr
  | Print of expr
  | Input of string
  | Invoke of expr
  | Spawn of expr
  | Return of expr
  | If of expr * stmt list * stmt list
  | While of expr * stmt list
  | For of string * expr * stmt list
  | Switch of expr * (expr * stmt list) list * stmt list
[@@deriving sexp_of]

type definition = {
  name : string located;
  parameters : string located list;
  body : stmt list;
}
[@@deriving sexp_of]

type item = Statement of stmt | Function of definition
[@@deriving sexp_of]
