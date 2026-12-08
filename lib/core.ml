type expr = Syntax.expr

type func = Syntax.func

type program =
  | Program of Syntax.program

let to_syntax (Program p) = p
