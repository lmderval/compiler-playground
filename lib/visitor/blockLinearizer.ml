open Ast

let rec merge l1 l2 = match l1 with [] -> l2 | h :: t -> h :: merge t l2

let rec linearize_stmt stmt =
  match stmt with
  | BaseAst.IfStmt (c, s1, s2) ->
      let s1 = linearize_stmt s1 in
      let s2 = linearize_stmt s2 in
      BaseAst.IfStmt (c, s1, s2)
  | BaseAst.WhileStmt (c, s) ->
      let s = linearize_stmt s in
      BaseAst.WhileStmt (c, s)
  | BaseAst.BlockStmt ss ->
      let ss = linearize_block ss in
      BaseAst.BlockStmt ss
  | BaseAst.AssignStmt (id, e) ->
      let e = linearize_expr e in
      BaseAst.AssignStmt (id, e)
  | BaseAst.PrintStmt e ->
      let e = linearize_expr e in
      BaseAst.PrintStmt e
  | BaseAst.ReturnStmt e ->
      let e = linearize_expr e in
      BaseAst.ReturnStmt e
  | _ -> stmt

and linearize_expr expr =
  match expr with
  | BaseAst.OperationExpr (e1, op, e2) ->
      let e1 = linearize_expr e1 in
      let e2 = linearize_expr e2 in
      BaseAst.OperationExpr (e1, op, e2)
  | BaseAst.FunctionExpr (ps, s) ->
      let s = linearize_stmt s in
      BaseAst.FunctionExpr (ps, s)
  | _ -> expr

and linearize_block stmts =
  match stmts with
  | [] -> []
  | BaseAst.BlockStmt ss :: t ->
      let ss = linearize_block ss in
      let t = linearize_block t in
      merge ss t
  | h :: t ->
      let h = linearize_stmt h in
      let t = linearize_block t in
      h :: t

let linearize_blocks stmt = linearize_stmt stmt
