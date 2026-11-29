type stmt =
  | DeclareStmt of string
  | AssignStmt of string * expr
  | PrintStmt of expr
  | ReturnStmt of expr
  | IfStmt of cond * stmt * stmt
  | WhileStmt of cond * stmt
  | BlockStmt of stmt list

and cond = expr * Operators.comparator * expr

and expr =
  | IdExpr of string
  | IntExpr of int
  | OperationExpr of expr * Operators.operator * expr
  | FunctionExpr of string list * stmt
