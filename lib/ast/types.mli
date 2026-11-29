type ty = AlphaTy of int | IntTy | VoidTy | FunctionTy of ty list * ty

val string_of_ty : ty -> string
val print_ty : out_channel -> ty -> unit
val create_alpha : ty list -> ty list * ty
val reduce_alpha : ty list -> int -> ty -> ty list
val retrieve_alpha : ty list -> int -> ty
val print_alpha : ty list -> unit
