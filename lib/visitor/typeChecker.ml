open Ast

let enter env = Hashtbl.create 16 :: env

let leave env =
  match env with
  | [] ->
      Printf.eprintf "failure: no scope to leave\n";
      exit 1
  | _ :: t -> t

let rec lookup env id =
  match env with
  | [] ->
      Printf.eprintf "binding error: no variable matching '%s'\n" id;
      exit 4
  | h :: t -> (
      match Hashtbl.find_opt h id with None -> lookup t id | Some ty -> ty)

let type_var env id alpha =
  match env with
  | [] ->
      Printf.eprintf "failure: no scope to push variable\n";
      exit 1
  | h :: _ ->
      let alpha, ty = Types.create_alpha alpha in
      Hashtbl.replace h id ty;
      (env, ty, alpha)

let rec type_var_list env ids alpha =
  match ids with
  | [] -> (env, [], alpha)
  | h :: t ->
      let env, ty, alpha = type_var env h alpha in
      let env, tys, alpha = type_var_list env t alpha in
      (env, ty :: tys, alpha)

let rec compute_return_type s =
  match s with
  | TypedAst.ReturnStmt e -> [ TypedAst.typeof e ]
  | TypedAst.BlockStmt ss -> compute_block_type ss
  | TypedAst.IfStmt (_, s1, s2) ->
      let tys1 = compute_return_type s1 in
      let tys2 = compute_return_type s2 in
      tys1 @ tys2
  | TypedAst.WhileStmt (_, s) ->
      let tys = compute_return_type s in
      tys
  | _ -> []

and compute_block_type ss =
  match ss with
  | [] -> []
  | [ s ] -> compute_return_type s
  | h :: t -> (
      let tys1 = compute_return_type h in
      let tys2 = compute_block_type t in
      match (tys1, tys2) with
      | [], [] -> []
      | tys, [] -> tys @ [ Types.VoidTy ]
      | tys1, tys2 -> tys1 @ tys2)

and compute_combine_type tys alpha =
  match tys with
  | [] -> (Types.VoidTy, alpha)
  | [ ty ] -> (ty, alpha)
  | ty1 :: t -> (
      let ty2, alpha = compute_combine_type t alpha in
      match (ty1, ty2) with
      | ty1, ty2 when ty1 = ty2 -> (ty1, alpha)
      | Types.AlphaTy n, ty | ty, Types.AlphaTy n ->
          let alpha = Types.reduce_alpha alpha n ty in
          (ty, alpha)
      | ty1, ty2 ->
          Printf.eprintf
            "typing error: types mismatch between return types: %s, %s\n"
            (Types.string_of_ty ty1) (Types.string_of_ty ty2);
          exit 5)

and type_return s alpha =
  let tys = compute_return_type s in
  compute_combine_type tys alpha

let rec type_stmt stmt env alpha =
  match stmt with
  | BaseAst.DeclareStmt id ->
      let env, ty, alpha = type_var env id alpha in
      (TypedAst.DeclareStmt (id, ty), env, alpha)
  | BaseAst.AssignStmt (id, e) -> (
      let id_ty = lookup env id in
      let e, env, alpha = type_expr e env alpha in
      match (id_ty, TypedAst.typeof e) with
      | ty1, ty2 when ty1 = ty2 -> (TypedAst.AssignStmt (id, e), env, alpha)
      | Types.AlphaTy n, ty | ty, Types.AlphaTy n ->
          let alpha = Types.reduce_alpha alpha n ty in
          (TypedAst.AssignStmt (id, e), env, alpha)
      | ty1, ty2 ->
          Printf.eprintf
            "typing error: types mismatch inside assignment: %s <- %s\n"
            (Types.string_of_ty ty1) (Types.string_of_ty ty2);
          exit 5)
  | BaseAst.PrintStmt e -> (
      let e, env, alpha = type_expr e env alpha in
      match TypedAst.typeof e with
      | Types.IntTy -> (TypedAst.PrintStmt e, env, alpha)
      | Types.AlphaTy n ->
          let alpha = Types.reduce_alpha alpha n Types.IntTy in
          (TypedAst.PrintStmt e, env, alpha)
      | ty ->
          Printf.eprintf "typing error: types mismatch inside print: %s\n"
            (Types.string_of_ty ty);
          exit 5)
  | BaseAst.ReturnStmt e ->
      let e, env, alpha = type_expr e env alpha in
      (TypedAst.ReturnStmt e, env, alpha)
  | BaseAst.IfStmt (c, s1, s2) ->
      let c, env, alpha = type_cond c env alpha in
      let s1, env, alpha = type_stmt s1 env alpha in
      let s2, env, alpha = type_stmt s2 env alpha in
      (TypedAst.IfStmt (c, s1, s2), env, alpha)
  | BaseAst.WhileStmt (c, s) ->
      let c, env, alpha = type_cond c env alpha in
      let s, env, alpha = type_stmt s env alpha in
      (TypedAst.WhileStmt (c, s), env, alpha)
  | BaseAst.BlockStmt ss ->
      let env = enter env in
      let ss, env, alpha = type_block ss env alpha in
      let env = leave env in
      (TypedAst.BlockStmt ss, env, alpha)

and type_block stmts env alpha =
  match stmts with
  | [] -> ([], env, alpha)
  | h :: t ->
      let h, env, alpha = type_stmt h env alpha in
      let t, env, alpha = type_block t env alpha in
      (h :: t, env, alpha)

and type_cond cond env alpha =
  match cond with
  | e1, op, e2 -> (
      let e1, env, alpha = type_expr e1 env alpha in
      let e2, env, alpha = type_expr e2 env alpha in
      match (TypedAst.typeof e1, TypedAst.typeof e2) with
      | Types.IntTy, Types.IntTy -> ((e1, op, e2), env, alpha)
      | Types.AlphaTy n, Types.IntTy | Types.IntTy, Types.AlphaTy n ->
          let alpha = Types.reduce_alpha alpha n Types.IntTy in
          ((e1, op, e2), env, alpha)
      | Types.AlphaTy n, Types.AlphaTy m ->
          let alpha = Types.reduce_alpha alpha n Types.IntTy in
          let alpha = Types.reduce_alpha alpha m Types.IntTy in
          ((e1, op, e2), env, alpha)
      | ty1, ty2 ->
          Printf.eprintf
            "typing error: types mismatch inside condition: %s, %s\n"
            (Types.string_of_ty ty1) (Types.string_of_ty ty2);
          exit 5)

and type_expr expr env alpha =
  match expr with
  | BaseAst.IdExpr id ->
      let ty = lookup env id in
      (TypedAst.IdExpr (id, ty), env, alpha)
  | BaseAst.IntExpr n -> (TypedAst.IntExpr (n, Types.IntTy), env, alpha)
  | BaseAst.OperationExpr (e1, op, e2) -> (
      let e1, env, alpha = type_expr e1 env alpha in
      let e2, env, alpha = type_expr e2 env alpha in
      match (TypedAst.typeof e1, TypedAst.typeof e2) with
      | Types.IntTy, Types.IntTy ->
          (TypedAst.OperationExpr ((e1, op, e2), Types.IntTy), env, alpha)
      | Types.AlphaTy n, Types.IntTy | Types.IntTy, Types.AlphaTy n ->
          let alpha = Types.reduce_alpha alpha n Types.IntTy in
          (TypedAst.OperationExpr ((e1, op, e2), Types.IntTy), env, alpha)
      | Types.AlphaTy n, Types.AlphaTy m ->
          let alpha = Types.reduce_alpha alpha n Types.IntTy in
          let alpha = Types.reduce_alpha alpha m Types.IntTy in
          (TypedAst.OperationExpr ((e1, op, e2), Types.IntTy), env, alpha)
      | ty1, ty2 ->
          Printf.eprintf
            "typing error: types mismatch inside operation: %s, %s\n"
            (Types.string_of_ty ty1) (Types.string_of_ty ty2);
          exit 5)
  | BaseAst.FunctionExpr (ps, s) ->
      let env, tys, alpha = type_var_list env ps alpha in
      let s, env, alpha = type_stmt s env alpha in
      let ty, alpha = type_return s alpha in
      (TypedAst.FunctionExpr ((ps, s), Types.FunctionTy (tys, ty)), env, alpha)

let rec reduce_type ty alpha =
  match ty with
  | Types.AlphaTy n -> (
      match Types.retrieve_alpha alpha n with
      | Types.AlphaTy m when m = n -> Types.AlphaTy n
      | ty -> reduce_type ty alpha)
  | Types.FunctionTy (tys, ty) ->
      let tys = reduce_type_list tys alpha in
      let ty = reduce_type ty alpha in
      Types.FunctionTy (tys, ty)
  | ty -> ty

and reduce_type_list tys alpha =
  match tys with
  | [] -> []
  | h :: t ->
      let h = reduce_type h alpha in
      let t = reduce_type_list t alpha in
      h :: t

let rec reduce_alpha_stmt stmt alpha =
  match stmt with
  | TypedAst.DeclareStmt (id, ty) ->
      let ty = reduce_type ty alpha in
      TypedAst.DeclareStmt (id, ty)
  | TypedAst.AssignStmt (id, e) ->
      let e = reduce_alpha_expr e alpha in
      TypedAst.AssignStmt (id, e)
  | TypedAst.PrintStmt e ->
      let e = reduce_alpha_expr e alpha in
      TypedAst.PrintStmt e
  | TypedAst.ReturnStmt e ->
      let e = reduce_alpha_expr e alpha in
      TypedAst.ReturnStmt e
  | TypedAst.IfStmt (c, s1, s2) ->
      let c = reduce_alpha_cond c alpha in
      let s1 = reduce_alpha_stmt s1 alpha in
      let s2 = reduce_alpha_stmt s2 alpha in
      TypedAst.IfStmt (c, s1, s2)
  | TypedAst.WhileStmt (c, s) ->
      let c = reduce_alpha_cond c alpha in
      let s = reduce_alpha_stmt s alpha in
      TypedAst.WhileStmt (c, s)
  | TypedAst.BlockStmt ss ->
      let ss = reduce_alpha_block ss alpha in
      TypedAst.BlockStmt ss

and reduce_alpha_block stmts alpha =
  match stmts with
  | [] -> []
  | h :: t ->
      let h = reduce_alpha_stmt h alpha in
      let t = reduce_alpha_block t alpha in
      h :: t

and reduce_alpha_cond cond alpha =
  match cond with
  | e1, op, e2 ->
      let e1 = reduce_alpha_expr e1 alpha in
      let e2 = reduce_alpha_expr e2 alpha in
      (e1, op, e2)

and reduce_alpha_expr expr alpha =
  match expr with
  | TypedAst.IdExpr (id, ty) ->
      let ty = reduce_type ty alpha in
      TypedAst.IdExpr (id, ty)
  | TypedAst.OperationExpr ((e1, op, e2), ty) ->
      let e1 = reduce_alpha_expr e1 alpha in
      let e2 = reduce_alpha_expr e2 alpha in
      let ty = reduce_type ty alpha in
      TypedAst.OperationExpr ((e1, op, e2), ty)
  | TypedAst.FunctionExpr ((ps, s), ty) ->
      let s = reduce_alpha_stmt s alpha in
      let ty = reduce_type ty alpha in
      TypedAst.FunctionExpr ((ps, s), ty)
  | e -> e

let type_check stmt =
  let stmt, _, alpha = type_stmt stmt (enter []) [] in
  let stmt = reduce_alpha_stmt stmt alpha in
  stmt
