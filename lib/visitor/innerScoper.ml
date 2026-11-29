open Ast

let rec scope_stmt stmt =
  match stmt with
  | BaseAst.IfStmt (c, s1, s2) ->
      let s1 = scope_stmt s1 in
      let s2 = scope_stmt s2 in
      BaseAst.IfStmt (c, BaseAst.BlockStmt [ s1 ], BaseAst.BlockStmt [ s2 ])
  | BaseAst.WhileStmt (c, s) ->
      let s = scope_stmt s in
      BaseAst.WhileStmt (c, BaseAst.BlockStmt [ s ])
  | BaseAst.BlockStmt ss ->
      let ss = scope_block ss in
      BaseAst.BlockStmt ss
  | BaseAst.AssignStmt (id, e) ->
      let e = scope_expr e in
      BaseAst.AssignStmt (id, e)
  | BaseAst.PrintStmt e ->
      let e = scope_expr e in
      BaseAst.PrintStmt e
  | BaseAst.ReturnStmt e ->
      let e = scope_expr e in
      BaseAst.ReturnStmt e
  | _ -> stmt

and scope_expr expr =
  match expr with
  | OperationExpr (e1, op, e2) ->
      let e1 = scope_expr e1 in
      let e2 = scope_expr e2 in
      BaseAst.OperationExpr (e1, op, e2)
  | FunctionExpr (ps, s) ->
      let s = scope_stmt s in
      BaseAst.FunctionExpr (ps, BaseAst.BlockStmt [ s ])
  | _ -> expr

and scope_block stmts =
  match stmts with
  | [] -> []
  | h :: t ->
      let h = scope_stmt h in
      let t = scope_block t in
      h :: t

let create_inner_scopes stmt = scope_stmt stmt
