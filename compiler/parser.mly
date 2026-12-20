%{
open Ast

let assignment expression =
  match expression.node with
  | Name name -> Binding name
  | Index (container, key) -> Element (container, key)
  | _ -> Source.error expression.span "expected a name or indexed assignment target"

let invocation expression =
  match expression.node with
  | Call _ -> Invoke expression
  | _ -> Source.error expression.span "expected a standalone function call"

let spawn expression =
  match expression.node with
  | Call _ -> Spawn expression
  | _ -> Source.error expression.span "expected a function call after YEET"
%}

%token EOF PRINT END DECLARE GLOBAL ITZ IF ELSE WHILE FOR IN
%token SWITCH CASE DEFAULT FUNCTION RETURN INPUT PLZ SPAWN
%token PLUS MINUS MULTIPLY DIVIDE LESS EQUAL
%token LPAREN RPAREN LBRACKET RBRACKET LBRACE RBRACE COMMA COLON QUESTION
%token TRUE FALSE
%token <string> IDENT INTEGER DECIMAL STRING
%start <Ast.item list> program
%%

program:
  | items = list(item) EOF { items }

item:
  | stmt = statement { Statement stmt }
  | FUNCTION name = located_name LPAREN parameters = separated_list(COMMA, located_name)
    RPAREN body = list(statement) PLZ { Function { name; parameters; body } }

located_name:
  | name = IDENT { at $startpos $endpos name }

statement:
  | DECLARE name = IDENT END { at $startpos $endpos (Declare name) }
  | GLOBAL name = IDENT END { at $startpos $endpos (Global name) }
  | lhs = named_postfix ITZ expr = expression END
      { at $startpos $endpos (Assign (assignment lhs, expr)) }
  | expr = named_postfix END { at $startpos $endpos (invocation expr) }
  | SPAWN expr = named_postfix END { at $startpos $endpos (spawn expr) }
  | PRINT expr = expression END { at $startpos $endpos (Print expr) }
  | INPUT name = IDENT END { at $startpos $endpos (Input name) }
  | RETURN expr = expression END { at $startpos $endpos (Return expr) }
  | IF condition = expression QUESTION yes = list(statement) no = else_arm PLZ
      { at $startpos $endpos (If (condition, yes, no)) }
  | WHILE condition = expression body = list(statement) PLZ
      { at $startpos $endpos (While (condition, body)) }
  | FOR name = IDENT IN values = expression body = list(statement) PLZ
      { at $startpos $endpos (For (name, values, body)) }
  | SWITCH subject = expression cases = list(case_arm) fallback = default_arm PLZ
      { at $startpos $endpos (Switch (subject, cases, fallback)) }

else_arm:
  | { [] }
  | ELSE body = list(statement) { body }

case_arm:
  | CASE value = expression body = list(statement) { (value, body) }

default_arm:
  | { [] }
  | DEFAULT body = list(statement) { body }

expression:
  | expr = sum { expr }
  | lhs = expression op = comparison rhs = sum
      { at $startpos $endpos (Binary (op, lhs, rhs)) }

sum:
  | expr = product { expr }
  | lhs = sum op = addition rhs = product
      { at $startpos $endpos (Binary (op, lhs, rhs)) }

product:
  | expr = postfix { expr }
  | lhs = product op = multiplication rhs = postfix
      { at $startpos $endpos (Binary (op, lhs, rhs)) }

comparison:
  | LESS { at $startpos $endpos Less }
  | EQUAL { at $startpos $endpos Equal }

addition:
  | PLUS { at $startpos $endpos Add }
  | MINUS { at $startpos $endpos Subtract }

multiplication:
  | MULTIPLY { at $startpos $endpos Multiply }
  | DIVIDE { at $startpos $endpos Divide }

postfix:
  | expr = named_postfix { expr }
  | expr = indexed(literal) { expr }

%inline named_postfix:
  | expr = indexed(named) { expr }

named:
  | name = IDENT { at $startpos $endpos (Name name) }
  | name = IDENT LPAREN args = separated_list(COMMA, expression) RPAREN
      { at $startpos $endpos (Call (name, args)) }

indexed(base):
  | expr = base { expr }
  | expr = indexed(base) LBRACKET key = expression RBRACKET
      { at $startpos $endpos (Index (expr, key)) }

literal:
  | value = INTEGER { at $startpos $endpos (Integer value) }
  | value = DECIMAL { at $startpos $endpos (Decimal value) }
  | value = STRING { at $startpos $endpos (Text value) }
  | TRUE { at $startpos $endpos (Boolean true) }
  | FALSE { at $startpos $endpos (Boolean false) }
  | LPAREN expr = expression RPAREN { { expr with span = Source.span $startpos $endpos } }
  | LBRACKET values = separated_list(COMMA, expression) RBRACKET
      { at $startpos $endpos (Array values) }
  | LBRACE fields = separated_list(COMMA, field) RBRACE
      { at $startpos $endpos (Object fields) }

field:
  | key = IDENT COLON value = expression { (key, value) }
  | key = STRING COLON value = expression { (key, value) }
