
%{
    open Ast
%}

%token <int> INT
%token <float> FLOAT
%token <bool> BOOL
%token <char> CHAR
%token <string> STRING
%token <string> IDENT
%token PLUS MINUS TIMES OVER
%token LPAREN RPAREN
%token LBRACKET RBRACKET COMMA CONS
%token FIRST REST
%token EQEQ GT LT GE LE
%token RARROW PIPE COMPOSE
%token LET REC EQUALS IN
%token IF THEN ELSE
%token COLON
%token EOF

%start <Ast.expr> main
%%
type_expr:
    | t = type_expr_list { t }
    | left = type_expr_list; RARROW; right = type_expr
        { FuncWT (left, right) }

type_expr_list:
    | t = type_expr_atom { t }
    | name = IDENT; elem = type_expr_atom
        { if name = "List" then ListWT elem
          else failwith (Printf.sprintf "unknown type constructor %s" name) }

type_expr_atom:
 | name = IDENT { NameWT name }
 | LPAREN; content = type_expr; RPAREN { content }

main:
    | e = expr; EOF { e }

expr:
    | e = cons_expr { e }
    | p = IDENT; RARROW; right = expr
        { Func (p, right) }
    | LET; name = IDENT; EQUALS; value = expr; IN; body = expr
        { Let (name, value, body) }
    | LET; name = IDENT; COLON ; t = type_expr; EQUALS; value = expr; IN; body = expr
        { Let (name, Anno (value, t), body) }
    | LET; REC; name = IDENT; EQUALS; value = expr; IN; body = expr
        { LetRec (name, value, body) }
    | LET; REC; name = IDENT; COLON ; t = type_expr; EQUALS; value = expr; IN; body = expr
        { LetRec (name, Anno (value, t), body) }
    | IF; cond = expr; THEN; then_expr = expr; ELSE; other_expr = expr
        { IfElse (cond, then_expr, other_expr) }

cons_expr:
    | e = pipe_expr { e }
    | first = pipe_expr; CONS; rest = cons_expr
        { Cons (first, rest) }
    | FIRST; xs = cons_expr
        { First (xs) }
    | REST; xs = cons_expr
        { Rest (xs) }

pipe_expr:
    | e = eq_expr { e }
    | left = pipe_expr; PIPE; right = eq_expr
        { Apply (right, left) }

eq_expr:
    | e = add_expr { e }
    | left = eq_expr; EQEQ; right = add_expr
        { BinOp (Equals, left, right) }
    | left = eq_expr; GT; right = add_expr
        { BinOp (GreaterThan, left, right) }
    | left = eq_expr; LT; right = add_expr
        { BinOp (LessThan, left, right) }
    | left = eq_expr; GE; right = add_expr
        { BinOp (GreaterEqual, left, right) }
    | left = eq_expr; LE; right = add_expr
        { BinOp (LessEqual, left, right) }

add_expr:
    | e = mul_expr { e }
    | left = add_expr; PLUS; right = mul_expr
        { BinOp (Add, left, right) }
    | left = add_expr; MINUS; right = mul_expr
        { BinOp (Sub, left, right) }
    | MINUS; operand = mul_expr
        { UnOp (UnaryMinus, operand) }

mul_expr:
    | e = compose_expr { e }
    | left = mul_expr; TIMES; right = compose_expr
        { BinOp (Mul, left, right) }
    | left = mul_expr; OVER; right = compose_expr
        { BinOp (Div, left, right) }

compose_expr:
    | e = app_expr { e }
    | func = app_expr; COMPOSE; arg = compose_expr
        { Apply (func, arg) }

app_expr:
    | e = atom_expr { e }
    | func = app_expr; arg = atom_expr
        { Apply (func, arg) }

atom_expr:
    | n = INT       { IntLit n }
    | n = FLOAT     { FloatLit n }
    | b = BOOL      { BoolLit b }
    | c = CHAR      { CharLit c }
    | s = STRING    { StringLit s }
    | x = IDENT     { Var x }
    | LPAREN; content = expr; RPAREN { content }
    | LPAREN; content = expr; COLON; t = type_expr; RPAREN { Anno (content, t) }
    | LBRACKET; items = expr_list; RBRACKET { ListExpr items }

expr_list:
    | { [] }
    | e = expr                          { [e] }
    | e = expr; COMMA; rest = expr_list { e :: rest }

