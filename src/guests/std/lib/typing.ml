(**********************************************************************)
(*                                                                    *)
(*              This file is part of the RFSM package                 *)
(*                                                                    *)
(*  Copyright (c) 2018-present, Jocelyn SEROT.  All rights reserved.  *)
(*                                                                    *)
(*  This source code is licensed under the license found in the       *)
(*  LICENSE file in the root directory of this source tree.           *)
(*                                                                    *)
(**********************************************************************)

module Syntax = Syntax
module Types = Types

module Env = Rfsm.Env
module Annot = Rfsm.Annot
module Location = Rfsm.Location

type env = {
    te_vars: Types.typ_scheme Env.t;
    te_tycons: (int * Types.typ) Env.t;  (** Type constructors, with arity and associated type *)
    te_ctors: Types.typ Env.t;  (** Data constructors, with target type. Ex: "true"->TyBool *)
    te_rfields: (Types.typ * Types.typ) Env.t;  (** Record fields, with source and target types *) 
    te_params: int Env.t  (** Type size parameters. E.g. [n=1], used in [int<n>] *)
    }

let mk_env () =
  { te_vars = Env.init Builtins.typing_env.prims;
    te_tycons = Env.init Builtins.typing_env.tycons;
    te_ctors = Env.init Builtins.typing_env.ctors;
    te_rfields = Env.empty;
    te_params = Env.empty; }

let pp_env fmt e = 
  let open Format in
  let pp_tycon fmt (arity,ty) = fprintf fmt "<%d,%a>" arity (Types.pp_typ ~abbrev:false) ty in
  fprintf fmt "@[<v>{@,vars=%a@,tycons=%a@,ctors=%a@,rfields=%a@,}@]@."
    (Env.pp ~sep:":" Types.pp_typ_scheme) e.te_vars
    (Env.pp ~sep:":" pp_tycon) e.te_tycons
    (Env.pp ~sep:":" (Types.pp_typ ~abbrev:false)) e.te_ctors
    (Env.pp ~sep:":" (fun fmt (_,ty) -> fprintf fmt "%a" (Types.pp_typ ~abbrev:true) ty)) e.te_rfields

let localize_env env = env (*{ env with te_vars = Rfsm.Env.localize env.te_vars }*)

exception Illegal_cast of Syntax.expr
exception Illegal_expr of Location.t * string
exception Illegal_parameter_value of Syntax.expr
exception Illegal_size of Location.t * string (* Invalid size annotation of an [int] type *)

let eval_param e = (** Static evaluation of type size parameters *)
  (* Note: this cannot go into [Static], as expected, because this will create a dependency loop btw modules :( *)
  (* TODO: extend this to allow, for instances, arithmetic expressions (such as [n+1] where [n] is a parameter) *)
  match e.Annot.desc with
  | Syntax.EInt v -> Value.Val_int (v,Value.Unsized)
  | Syntax.EBool v -> Value.Val_bool v
  | Syntax.EFloat v -> Value.Val_float v
  | Syntax.EChar v -> Value.Val_char v
  | _ -> raise (Illegal_parameter_value e)

let lookup ~exc v env = 
  try Env.find v env 
  with Not_found -> raise exc

let lookup_var ~loc v env =
  Types.type_instance @@ lookup ~exc:(Rfsm.Ident.Undefined ("symbol",loc,v)) v env.te_vars
let lookup_tycon ~loc v env =
  lookup ~exc:(Rfsm.Ident.Undefined ("type constructor",loc,v)) v env.te_tycons
let lookup_ctor ~loc v env =
  lookup ~exc:(Rfsm.Ident.Undefined ("value constructor",loc,v)) v env.te_ctors
let lookup_rfield ~loc v env =
  lookup ~exc:(Rfsm.Ident.Undefined ("record field",loc,v)) v env.te_rfields

let add_var ~scope env (v,ty) =
  let ts = match scope with
    | Rfsm.Ident.Global -> Types.generalize ty
    | Rfsm.Ident.Local -> Types.trivial_scheme ty in
  { env with te_vars = Env.add v ts env.te_vars }
let add_param env (p,e) =
  match eval_param e with
  | Value.Val_int (v,_) -> { env with te_params = Env.add p v env.te_params }
  | _ -> env  (* Non-int parameters are handled by the static substitution process *)

let add_env exc env (k,v)  =
  if not (Env.mem k env) then Env.add k v env  
  else raise exc

let warned = Hashtbl.create 8 (* Locations for which a warning has already been issued *)

let warning ~loc msg = 
  (* Prints a warning, prefixed with the file name and line number corresponding to location [loc], if available.
     A warning is printed only once for a given location (the same type expression may be typed several times) *)
  let Rfsm.Location.Loc (f,c1,_) = loc in
  if Hashtbl.mem warned (f,c1,msg) then () else begin
  Hashtbl.add warned (f,c1,msg) ();
  let line = 
    try
      let ic = open_in f in
      let n = ref 1 in
      (try for _ = 1 to c1 do if input_char ic = '\n' then incr n done with End_of_file -> ());
      close_in ic;
      Some !n
    with _ -> None in
  match line with
  | Some n -> Rfsm.Misc.warning (Printf.sprintf "File \"%s\", line %d: %s" f n msg)
  | None -> Rfsm.Misc.warning msg
  end

let rec type_of_type_expr env te =
  let ty =
    match te.Annot.desc with
    | Syntax.TeConstr (c,[],[]) when c.Rfsm.Ident.id = "int" ->
       Types.type_unsized_int ()
    | Syntax.TeConstr (c,[],[]) ->
       snd @@ lookup_tycon ~loc:te.Annot.loc c env
    | Syntax.TeConstr (c,args,sz) ->
       let name = match c.Rfsm.Ident.id with "uint" | "sint" -> "int" | n -> n in (* All integers are [int]s *)
       Types.TyConstr (name, List.map (type_of_type_expr env) args, size_of_size_expr env ~loc:te.Annot.loc c sz) in
  te.Annot.typ <- ty;
  ty

and size_of_size_expr env ~loc c se = 
  let size_val_of s = match s with
  | Syntax.SzConst c -> Types.SzConst c
  | Syntax.SzParam i -> 
     if Env.mem i env.te_params
     then Types.SzConst (Env.find i env.te_params)   (* When typing FSM instances, resolve type parameters *)
     else Types.SzParam i in                         (* When typing FSM models *)
  let check_int_size name sz = (* A size must be at least 1 and the lower bound of a range at most its upper bound *)
    begin match sz with
    | Types.SzVal1 (Types.SzConst n) 
    | Types.SzSigned (Types.SzConst n) when n < 1 ->
       raise (Illegal_size (loc, Printf.sprintf "%s<%d> : the size must be at least 1" name n))
    | Types.SzVal2 (Types.SzConst lo, Types.SzConst hi) when lo > hi ->
       raise (Illegal_size (loc, Printf.sprintf "int<%d:%d> : the lower bound must not exceed the upper bound" lo hi))
    | _ -> ()
    end;
    sz in
  match c.Rfsm.Ident.id, se with
  | "uint", [s] -> check_int_size "uint" (Types.SzVal1 (size_val_of s))
  | "sint", [s] -> check_int_size "sint" (Types.SzSigned (size_val_of s))
  | "int", [s] ->
     let sz = check_int_size "int" (Types.SzVal1 (size_val_of s)) in
     let n = Rfsm.Ext.Format.to_string Syntax.pp_type_size s in
     warning ~loc (Printf.sprintf "the type int<%s> is deprecated, use uint<%s> instead" n n);
     sz
  | "int", [s1;s2] -> check_int_size "int" (Types.SzVal2 (size_val_of s1, size_val_of s2))
  | "int", [] -> Types.SzNone
  | "array", [] -> Types.new_size_var ()  (* Special case *)
  | _, [] -> Types.SzNone
  | _, [s] -> Types.SzVal1 (size_val_of s)
  | _, [s1;s2] -> Types.SzVal2 (size_val_of s1, size_val_of s2)
  | _, _ -> Rfsm.Misc.fatal_error "Typing.size_of_size_expr" (* Should not occur due to syntax definition *)

let rec type_expression env e =
  let loc = e.Annot.loc in
  let ty = match e.Annot.desc with
    | Syntax.EVar v -> lookup_var ~loc:e.Annot.loc v env
    | Syntax.EInt _ -> Types.type_any_int ()
    | Syntax.EBool _ -> Types.type_bool ()
    | Syntax.EFloat _ -> Types.type_float ()
    | Syntax.EChar _ -> Types.type_char ()
    | Syntax.EBinop (op,e1,e2) ->
       let ty_fn = lookup_var ~loc:e.Annot.loc op env in
       let ty_args = List.map (type_expression env) [e1;e2] in
       begin match ty_args with
       | [t1; t2] when is_comparison op && is_int_conversion t1 t2 ->
          (* Comparison between an [int] and an integer of another kind : the latter is implicitly converted *)
          Types.type_bool ()
       | _ -> 
          let ty = type_application ~loc:e.Annot.loc env ty_fn ty_args in
          if is_bit_op op then check_bit_op_type ~loc:e.Annot.loc ~what:("operator " ^ op.Rfsm.Ident.id) ty;
          ty
       end
    | Syntax.ECon0 c -> lookup_ctor ~loc:e.Annot.loc c env
    | Syntax.EIndexed (a,i) ->
       let r = type_indexed_expr ~loc:e.Annot.loc env a i (* shared with type_lval *) in
       r
    | Syntax.ERanged (a,i1,i2) ->
       let r = type_ranged_expr ~loc:e.Annot.loc env a i1 i2 (* shared with type_lval *) in
       r
    | Syntax.EArrExt [] -> Rfsm.Misc.fatal_error "Guest.Typing.type_expression: empty array" (* should not happen *)
    | Syntax.EArrExt ((e1::es) as exps) -> 
       let ty_e1 = type_expression env e1 in
       List.iter (function e -> Types.unify ~loc ty_e1 (type_expression env e)) es;
       Types.type_sized_array ty_e1 (SzConst (List.length exps))
    | Syntax.ECond (e1,e2,e3) ->
       let ty_e1 = type_expression env e1 in
       let ty_e2 = type_expression env e2 in
       let ty_e3 = type_expression env e3 in
       Types.unify ~loc ty_e1 (Types.type_bool ());
       Types.unify ~loc ty_e2 ty_e3;
       ty_e2
  | Syntax.ECast (e',te) ->
      let ty_e = Types.real_type @@ type_expression env e' in
      let ty_t = Types.real_type @@ type_of_type_expr env te in
      type_cast e ty_e ty_t 
  | Syntax.EFapp (f,es) ->
      let ty_args = List.map (type_expression env) es in
      let ty_fn = lookup_var ~loc:e.Annot.loc f env in
      type_application ~loc:e.Annot.loc env ty_fn ty_args
  | Syntax.ERecord (r,f) ->
     begin match lookup_var ~loc:e.Annot.loc r env with
       | TyRecord (_,fs) ->
          begin
            try List.assoc f fs
            with Not_found -> raise (Rfsm.Ident.Undefined ("record field",e.Annot.loc, Rfsm.Ident.mk f))
          end
       | ty ->
          raise (Illegal_expr (e.Annot.loc, "not a record"))
     end 
  | Syntax.ERecordExt [] -> 
     Rfsm.Misc.fatal_error "Guest.Typing.type_expression: empty record extension" (* should not happen *)
  | Syntax.ERecordExt ((f,_)::_ as fs) -> 
     let f' = Rfsm.Ident.(mk ~scope:Global f) in
     let _, ty_r = lookup_rfield ~loc:e.Annot.loc f' env in
     let name = match ty_r with
       | TyRecord(name, _) -> name
       | _ -> Rfsm.Misc.fatal_error "Guest.Typing.type_expression" in
     let ty_fs = List.map (fun (n,e) -> n, type_expression env e) fs in
     Types.TyRecord (name, ty_fs)
  in
  e.Annot.typ <- ty;
  ty

and is_comparison op = List.mem op.Rfsm.Ident.id ["="; "!="; "<"; ">"; "<="; ">="]

and is_bit_op op = List.mem op.Rfsm.Ident.id [">>"; "<<"; "&"; "|"; "^"]

and check_bit_op_type ~loc ~what ty =
  (* Bit level operations (shifts, bitwise logical operations and bit extraction) are only allowed on [uint<n>]
     and [sint<n>] values. The case of a size variable corresponds to operations on integer constants only *)
  match Types.real_type ty with
  | TyConstr ("int",[],sz) ->
     begin match Types.real_size sz with
     | SzNone | SzVal2 _ -> 
        raise (Illegal_expr (loc, Rfsm.Ext.Format.to_string 
          (fun fmt () -> Format.fprintf fmt "%s applied to a value of type %a ; bit level operations are only allowed on uint<n> and sint<n> values (a conversion with \"::\" may be needed)" what (Types.pp_typ ~abbrev:false) ty) ()))
     | _ -> ()
     end
  | _ -> ()

and check_bit_bounds ~loc ty i1 i2 =
  (* When the bounds [hi=i1] and [lo=i2] of a bit range extraction are constant, check that 0 <= lo <= hi <= n-1,
     where [n] is the size of the extracted value (if known). Non-constant bounds are checked by the interpreter *)
  match i1.Annot.desc, i2.Annot.desc with
  | Syntax.EInt hi, Syntax.EInt lo ->
     let n = match Types.real_type ty with
       | TyConstr (_, _, (SzVal1 (SzConst n) | SzSigned (SzConst n))) -> Some n
       | _ -> None in
     let ok = 0 <= lo && lo <= hi && (match n with Some n -> hi <= n-1 | None -> true) in
     if not ok then
       raise (Illegal_expr (loc, Rfsm.Ext.Format.to_string 
         (fun fmt () ->
           if i1 == i2 then Format.fprintf fmt "invalid bit index [%d] for a value of type %a" hi (Types.pp_typ ~abbrev:false) ty
           else Format.fprintf fmt "invalid bit range [%d:%d] for a value of type %a" hi lo (Types.pp_typ ~abbrev:false) ty) ()))
  | _, _ -> ()

and is_int_conversion t1 t2 = 
  (* [true] iff one of [t1] and [t2] is [int] and the other one an integer of another kind ([uint<n>], [sint<n>] or
     [int<lo:hi>]). The latter can then be implicitly converted to [int] *)
  match Types.real_type t1, Types.real_type t2 with
  | TyConstr ("int",[],sz1), TyConstr ("int",[],sz2) ->
     Types.is_unsized_int_size sz1 && Types.is_sized_int_size sz2
     || Types.is_sized_int_size sz1 && Types.is_unsized_int_size sz2
  | _, _ -> false

and type_application ~loc env ty_fn ty_args =
  let open Types in
  let ty_arg = match ty_args with [t] -> t | ts -> TyProduct ts in
  let ty_result = new_type_var () in
  unify ~loc ty_fn (TyArrow (ty_arg,ty_result));
  Types.real_type ty_result

and type_indexed_expr ~loc env a i = 
  let ty_i = type_expression env i in
  Types.unify ~loc:i.Annot.loc ty_i (Types.type_any_int ());
  match lookup_var ~loc a env with
  | TyConstr ("int", _, _) as ty -> 
     check_bit_op_type ~loc ~what:"bit extraction" ty;
     check_bit_bounds ~loc ty i i;
     Types.type_sized_int (SzVal1 (SzConst 1))
  | TyConstr ("array", [t'], _) -> t'
  | _ -> raise (Illegal_expr (loc, "only int's and array's can be indexed"))

and type_ranged_expr ~loc env a i1 i2 = 
  let ty_i1 = type_expression env i1 in
  let ty_i2 = type_expression env i2 in
  Types.unify ~loc:i1.Annot.loc ty_i1 (Types.type_any_int ());
  Types.unify ~loc:i2.Annot.loc ty_i2 (Types.type_any_int ());
  match lookup_var ~loc a env with
  | TyConstr("int",_,_) as ty ->
     check_bit_op_type ~loc ~what:"bit range extraction" ty;
     check_bit_bounds ~loc ty i1 i2;
     let sz = 
       begin match i1.Annot.desc, i2.Annot.desc, Types.real_type ty with 
      | Syntax.EInt hi, Syntax.EInt lo, _ -> 
         Types.SzVal1 (SzConst (hi-lo+1)) (* The result size can here be statically determined ... *)
      | _, _, TyConstr (_, _, (SzVal1 v | SzSigned v)) -> 
         Types.SzVal1 v (* ... otherwise, it is the size of the extracted value *)
      | _, _, _ -> Rfsm.Misc.fatal_error "Guest.Typing.type_ranged_expr"
       end  in
     Types.type_sized_int sz 
  | ty -> raise (Types.Type_conflict (loc, ty, Types.type_unsized_int ()))

and type_cast e t1 t2 = match t1, t2 with
  | TyConstr("int",_,_), TyConstr("int",_,_)
  | TyConstr("int",_,_), TyConstr("bool",_,_)
  | TyConstr("int",_,_), TyConstr ("char",_,_)
  | TyConstr ("char",_,_), TyConstr("int",_,_)
  | TyConstr("int",_,_), TyConstr ("float",_,_)
  | TyConstr("bool",_,_), TyConstr("bool",_,_)
  | TyConstr ("float",_,_), TyConstr ("float",_,_)
  | TyConstr ("float",_,_), TyConstr("int",_,_) -> t2
  | _, _ -> raise (Illegal_cast e)

let type_type_decl env td =
  let add_tycon ty env (name,arity) = add_env (Rfsm.Ident.Duplicate ("type constructor", td.Annot.loc, name)) env (name,(arity,ty)) in
  let add_ctor ty env name =
    let nm = Rfsm.Ident.(mk ~scope:Global name) in
    add_env (Rfsm.Ident.Duplicate ("value constructor", td.Annot.loc, nm)) env (nm,ty) in
  let add_rfield ty lenv (name,te) =
    let ty' = type_of_type_expr env te in 
    let nm = Rfsm.Ident.(mk ~scope:Global name) in
    add_env (Rfsm.Ident.Duplicate ("record field name", td.Annot.loc, nm)) lenv (nm,(ty',ty)) in
  let ty,env' = match td.Annot.desc with
    | Syntax.TD_Enum (name, ctors) -> 
       let ty = Types.TyConstr (name.Rfsm.Ident.id, [], SzNone) in
       ty,
       { env with te_tycons = add_tycon ty env.te_tycons (name,0);
                  te_ctors = List.fold_left (add_ctor ty) env.te_ctors ctors }
    | Syntax.TD_Record (name, fields) -> 
       let ty = Types.TyRecord (name.Rfsm.Ident.id, List.map (function (n,te) -> (n, type_of_type_expr env te)) fields) in
       ty,
       { env with te_tycons = add_tycon ty env.te_tycons (name,0);
                  te_rfields = List.fold_left (add_rfield ty) env.te_rfields fields }
    | Syntax.TD_Alias (name,te) ->
       let ty = type_of_type_expr env te in 
       ty, 
       { env with te_tycons = add_tycon ty env.te_tycons (name,0) }
  in
  td.Annot.typ <- ty;
  env'

let type_lval env l =
  let ty = match l.Annot.desc with
    | Syntax.LvalVar x -> lookup_var ~loc:l.Annot.loc x env
    | Syntax.LvalIndex (a,i) -> type_indexed_expr ~loc:l.Annot.loc env a i
    | Syntax.LvalRange (a,i1,i2) -> type_ranged_expr ~loc:l.Annot.loc env a i1 i2
    | Syntax.LvalRField (x,f) -> 
       begin match lookup_var ~loc:l.Annot.loc x env with
       | TyRecord (_,fs) -> 
          begin
            try List.assoc f fs 
            with Not_found -> raise (Rfsm.Ident.Undefined ("record field",l.Annot.loc, Rfsm.Ident.mk f))
          end
       | _ -> Rfsm.Misc.fatal_error "Guest.Typing.type_lval"
       end
  in
  l.Annot.typ <- ty;
  ty

exception Type_conflict of Location.t * Types.typ * Types.typ

let type_check ~loc ty ty' =
  try
    Types.unify ~loc ty ty'
  with 
    Types.Type_conflict (loc,ty,ty') ->
      raise (Type_conflict(loc,ty,ty'))

let type_check_assign ~loc ty ty' =
  (* A value of type [ty'] can be assigned to a variable or an output of type [ty] if [ty] and [ty'] can be unified or
     if [ty] is [int] and [ty'] an integer of another kind, which is then implicitly converted *)
  match Types.real_type ty, Types.real_type ty' with
  | TyConstr ("int",[],sz), TyConstr ("int",[],sz') when Types.is_unsized_int_size sz && Types.is_sized_int_size sz' -> ()
  | _, _ -> type_check ~loc ty ty'
