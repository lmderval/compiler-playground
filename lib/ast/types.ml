type ty = AlphaTy of int | IntTy | VoidTy | FunctionTy of ty list * ty

let rec string_of_ty ty =
  match ty with
  | AlphaTy n -> Printf.sprintf "a'%d" n
  | IntTy -> "int"
  | VoidTy -> "void"
  | FunctionTy (ps, ret) ->
      Printf.sprintf "(%s)->%s" (string_of_ty_list ps) (string_of_ty ret)

and string_of_ty_list tys =
  match tys with
  | [] -> ""
  | [ ty ] -> string_of_ty ty
  | ty :: t -> Printf.sprintf "%s,%s" (string_of_ty ty) (string_of_ty_list t)

let print_ty chan ty = output_string chan (string_of_ty ty)

let create_alpha alpha =
  let ty = AlphaTy (List.length alpha) in
  (alpha @ [ ty ], ty)

let rec reduce_alpha alpha n ty =
  let prefix = List.take n alpha in
  let suffix = List.drop n alpha in
  match suffix with
  | [] ->
      Printf.eprintf "typing error: no alpha type to reduce\n";
      exit 5
  | h :: t -> (
      match h with
      | _ when h = ty -> alpha
      | AlphaTy m when m = n -> prefix @ (ty :: t)
      | AlphaTy m ->
          let alpha = prefix @ (ty :: t) in
          reduce_alpha alpha m ty
      | _ ->
          Printf.eprintf
            "typing error: alpha type mismatch: %s (alpha type) <- %s\n"
            (string_of_ty h) (string_of_ty ty);
          exit 5)

let rec retrieve_alpha alpha n =
  match List.nth alpha n with
  | AlphaTy m when m = n -> AlphaTy n
  | AlphaTy m -> retrieve_alpha alpha m
  | ty -> ty

let rec print_alpha_list alpha n =
  match alpha with
  | [] -> ()
  | h :: t ->
      Printf.printf "  a'%d -> %a\n" n print_ty h;
      print_alpha_list t (n + 1)

and print_alpha alpha =
  Printf.printf "[\n";
  print_alpha_list alpha 0;
  Printf.printf "]\n"
