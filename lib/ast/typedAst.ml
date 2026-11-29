type stmt =
  | DeclareStmt of string * Types.ty
  | AssignStmt of string * expr
  | PrintStmt of expr
  | ReturnStmt of expr
  | IfStmt of cond * stmt * stmt
  | WhileStmt of cond * stmt
  | BlockStmt of stmt list

and cond = expr * Operators.comparator * expr

and expr =
  | IdExpr of string * Types.ty
  | IntExpr of int * Types.ty
  | OperationExpr of (expr * Operators.operator * expr) * Types.ty
  | FunctionExpr of (string list * stmt) * Types.ty

let typeof expr =
  match expr with
  | IdExpr (_, ty) -> ty
  | IntExpr (_, ty) -> ty
  | OperationExpr (_, ty) -> ty
  | FunctionExpr (_, ty) -> ty
