open Ast

let rec simplify_stmt stmt =
  match stmt with
  | BaseAst.IfStmt (c, s1, s2) ->
      BaseAst.IfStmt (c, simplify_stmt s1, simplify_stmt s2)
  | BaseAst.WhileStmt (c, s) -> BaseAst.WhileStmt (c, simplify_stmt s)
  | BaseAst.BlockStmt ss -> (
      match ss with
      | [ ss1 ] -> (
          match ss1 with
          | BaseAst.BlockStmt _ -> simplify_stmt ss1
          | _ -> BaseAst.BlockStmt (simplify_block ss))
      | _ -> BaseAst.BlockStmt (simplify_block ss))
  | BaseAst.AssignStmt (id, e) ->
      let e = simplify_expr e in
      BaseAst.AssignStmt (id, e)
  | BaseAst.PrintStmt e ->
      let e = simplify_expr e in
      BaseAst.PrintStmt e
  | BaseAst.ReturnStmt e ->
      let e = simplify_expr e in
      BaseAst.ReturnStmt e
  | _ -> stmt

and simplify_expr expr =
  match expr with
  | BaseAst.OperationExpr (e1, op, e2) ->
      let e1 = simplify_expr e1 in
      let e2 = simplify_expr e2 in
      BaseAst.OperationExpr (e1, op, e2)
  | BaseAst.FunctionExpr (ps, s) ->
      let s = simplify_stmt s in
      BaseAst.FunctionExpr (ps, s)
  | _ -> expr

and simplify_block stmts =
  match stmts with [] -> [] | h :: t -> simplify_stmt h :: simplify_block t

let simplify_blocks stmt = simplify_stmt stmt
