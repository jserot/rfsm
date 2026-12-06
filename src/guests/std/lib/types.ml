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

module Location = Rfsm.Location

let print_full_types = ref false (* for debug only *)

let set_print_full_types, reset_print_full_types =
 let st = ref false in
 (fun () -> st := !print_full_types; print_full_types := true),
 (fun () -> print_full_types := !st)

type typ =
  | TyVar of typ var
  | TyArrow of typ * typ
  | TyProduct of typ list
  | TyConstr of string * typ list * siz (** name, args, size annotation *)
  | TyRecord of string * (string * typ) list    (** Name, fields *)

and siz = 
  | SzNone                (** For [int], no size *)
  | SzVar of siz var
  | SzVal1 of size_value  (** For [uint<n>] and array dimension *)
  | SzSigned of size_value  (** For [sint<n>] *)
  | SzVal2 of size_value * size_value  (** For [int<lo:hi>] and 2D array dimensions *)

(* Note: the four kinds of integers are all represented by the type constructor ["int"], distinguished by their size
   annotation : [int] ([SzNone]), [uint<n>] ([SzVal1]), [sint<n>] ([SzSigned]) and [int<lo:hi>] ([SzVal2]).
   A size variable ([SzVar]) stands for any of them (type of integer constants and of the builtin operators). *)

and size_value = 
  | SzConst of int
  | SzParam of Rfsm.Ident.t

and 'a var =
  { stamp: int;             (* for debug only *)
    mutable value: 'a value }

and 'a value =
  | Unknown
  | Known of 'a

type typ_scheme =
  { ts_tparams: (typ var) list;
    ts_sparams: (siz var) list;
    ts_body: typ }

(* Type variables *)
  
let new_stamp =
  let cnt = ref 0 in
  function () -> incr cnt; !cnt

let make_var () = { stamp=new_stamp (); value = Unknown }
let new_type_var () = TyVar (make_var ())
let new_size_var () = SzVar (make_var ())

(* Builders *)

let no_type = TyProduct []

let type_arrow t1 t2 = TyArrow (t1, t2)
let type_arrow2 t1 t2 t3 = type_arrow t1 (type_arrow t2 t3)
let type_product = function
  | [t] -> t
  | ts -> TyProduct ts
let type_int sz = TyConstr ("int", [], sz)
let type_unsized_int () = TyConstr ("int", [], SzNone) (* type [int] *)
let type_any_int () = TyConstr ("int", [], new_size_var ()) (* any integer type (type of integer constants) *)
let type_sized_int sz = TyConstr ("int", [], sz)
let type_ranged_int lo hi = TyConstr ("int", [], SzVal2 (lo,hi))

let is_unsized_int_size sz = match sz with SzNone -> true | _ -> false
let is_sized_int_size sz = match sz with SzVal1 _ | SzSigned _ | SzVal2 _ -> true | _ -> false

let type_unsized_array t = TyConstr ("array", [t], new_size_var ())
let type_sized_array t sz = TyConstr ("array", [t], SzVal1 sz)

let type_event () = TyConstr ("event", [], SzNone)
let type_bool () = TyConstr ("bool", [], SzNone)
let type_float () = TyConstr ( "float", [], SzNone)
let type_char () = TyConstr ( "char", [], SzNone)

let mk_type_constr0 c = TyConstr (c, [], SzNone)
let is_type_constr0 c ty = match ty with
  | TyConstr (c', [], _) when c=c' -> true
  | _ -> false
let is_event_type t = is_type_constr0 "event" t 
let is_bool_type t = is_type_constr0 "bool" t 
let mk_type_fun ty_args ty_res = type_arrow (type_product ty_args) ty_res

let rec type_repr = function
  | TyVar ({value = Known ty1; _} as var) ->
      let ty = type_repr ty1 in
      var.value <- Known ty;
      ty
  | ty -> ty

let rec size_repr = function
  | SzVar ({value = Known sz1; _} as var) ->
      let sz = size_repr sz1 in
      var.value <- Known sz;
      sz
  | sz -> sz

(* Real type : path compression + unabbreviation *)

let rec real_type ty = 
  match type_repr ty with
  | TyVar { value=Known ty'; _} -> ty'
  | TyArrow (ty1,ty2) -> TyArrow (real_type ty1, real_type ty2)
  | TyProduct ts  -> TyProduct (List.map real_type ts)        
  | TyConstr (c, ts, sz) -> TyConstr (c, List.map real_type ts, real_size sz)
  | TyRecord (name, fds) -> TyRecord (name, List.map (function (n,ty') -> n, real_type ty') fds)
  | ty -> ty

and real_size sz = 
  match size_repr sz with
  | SzVar { value=Known sz'; _} -> sz'
  | sz -> sz

(* Generalisation / instanciation *)

let vars_of ty = (* Returns the lists of type and size variables occuring in [t] *)
    let tvars, svars = ref [], ref [] in
    let rec scan_ty t =
      match type_repr t with
      | TyVar var ->
          if not (List.memq var !tvars) then tvars := var :: !tvars
      | TyArrow (t1, t2) ->
          scan_ty t1;
          scan_ty t2
      | TyProduct ts ->
          List.iter scan_ty ts
      | TyConstr (_, args, sz) ->
          List.iter scan_ty args;
          scan_sz sz
      | TyRecord (_, fs) ->
         List.iter (fun (_, t) -> scan_ty t) fs
    and scan_sz sz = 
      match size_repr sz with 
      | SzVar var -> 
          if not (List.memq var !svars) then svars := var :: !svars
      | _ -> () in
    scan_ty ty;
    (!tvars, !svars)

let generalize t =
  (* Turn a type [t] into a type scheme by extracting all type and size variables occuring in [t] *)
  (* This a simplified version of the classical [generalize] function in which all variables are taken as generic *)  
  let tvars, svars = vars_of t in 
  { ts_tparams = tvars; ts_sparams = svars; ts_body = t }

let trivial_scheme ty =
  { ts_tparams = []; ts_sparams = []; ts_body = ty }

let rec copy tvbs svbs ty =
  (* Make a copy a type, replacing all type (resp. size) variables occuring in [tvbs] (resp. svbs) by fresh copies *)
  let rec copy ty = 
    match type_repr ty with
    | TyVar var as ty ->
        begin try
          List.assq var tvbs
        with Not_found ->
            ty
        end
    | TyArrow (ty1, ty2) ->
       TyArrow (copy ty1, copy ty2)
    | TyProduct ts ->
       TyProduct (List.map copy ts)
    | TyConstr (c, args, sz) ->
       TyConstr (c, List.map copy args, copy_size ty svbs sz)
    | TyRecord (nm, fds) ->
       TyRecord(nm, List.map (function (n,t) -> n, copy t) fds) in
  copy ty

and copy_size ty svbs sz =
  match size_repr sz with
  | SzVar var as sz ->
      begin try
        List.assq var svbs 
      with Not_found ->
        sz
      end
  | sz -> sz

let type_instance ts =
  (* Take an instance of a type scheme, replacing all its generic variables by fresh ones *)
  let tvars = List.map (fun var -> (var, new_type_var())) ts.ts_tparams in
  let svars = List.map (fun var -> (var, new_size_var())) ts.ts_sparams in
  copy tvars svars ts.ts_body

let size_of_type t =
  match real_type t with
  | TyConstr (_, _, SzVal1 (SzConst s)) -> [s]
  | TyConstr (_, _, SzSigned (SzConst s)) -> [s] (* TO FIX: signedness is not yet taken into account by the interpreter *)
  | TyConstr (_, _, SzVal2 ((SzConst s1,SzConst s2))) -> [s1;s2]
  | _ -> []

(* Type unification - the classical algorithm *)

exception Type_circularity of Location.t * typ * typ
exception Type_conflict of Location.t * typ * typ

let rec unify ~loc ty1 ty2 =
  let val1 = real_type ty1
  and val2 = real_type ty2 in
  if val1 == val2 then () else
  match (val1, val2) with
  | TyVar v1, TyVar v2 when v1==v2 -> 
      ()
  | TyVar var, ty ->
      occur_check ~loc var ty;
      var.value <- Known ty
  | ty, TyVar var ->
      occur_check ~loc var ty;
      var.value <- Known ty
  | TyArrow(ty1, ty2), TyArrow(ty1', ty2') ->
      unify ~loc ty1 ty1';
      unify ~loc ty2 ty2'
  | TyProduct ts1, TyProduct ts2 when List.length ts1 = List.length ts2 ->
      List.iter2 (unify ~loc) ts1 ts2
  | TyConstr (constr1, args1, sz1), TyConstr (constr2, args2, sz2)
       when constr1=constr2 && List.length args1 = List.length args2 ->
     begin
       try
         List.iter2 (unify ~loc) args1 args2;
         unify_size ~loc constr1 (val1,val2) sz1 sz2
      with
        Invalid_argument _ -> raise (Type_conflict(loc,val1,val2))
     end
  | TyRecord (nm1,fds1), TyRecord (nm2,fds2) ->
     (* TODO: what do we do with nm1 and nm2 ? *)
     List.iter2
       (fun (n1,t1) (n2,t2) ->
         if n1 = n2
         then unify ~loc t1 t2
         else raise (Type_conflict(loc,val1,val2)))
       fds1 fds2
  | _, _ ->
      raise (Type_conflict(loc,val1,val2))

and unify_size ~loc c (ty1,ty2) sz1 sz2 =
  let s1 = real_size sz1
  and s2 = real_size sz2 in
  if s1 == s2 then ()
  else match s1, s2 with
    | SzVar var1, SzVar var2 when var1 == var2 -> ()
    | SzVar var, sz ->
        occur_check_size ~loc (ty1,ty2) var sz;
        var.value <- Known sz
    | sz, SzVar var ->
        occur_check_size ~loc (ty1,ty2) var sz;
        var.value <- Known sz
    | SzVal1 v1, SzVal1 v2 
    | SzSigned v1, SzSigned v2 ->
       unify_size_value ~loc c (ty1,ty2) v1 v2
    | SzVal2 (v11,v12), SzVal2 (v21,v22) ->
       unify_size_value ~loc c (ty1,ty2) v11 v21;
       unify_size_value ~loc c (ty1,ty2) v12 v22
    (* | SzVal1 s1, SzVal2 (lo2,hi2), "int" when lo2 >= 0 && lo2 < Rfsm.Misc.pow2 s1 && hi2 >= 0 && hi2 < Rfsm.Misc.pow2 s1 -> ()  
     * | SzVal2 (lo2,hi2), SzVal1 s1, "int" when lo2 >= 0 && lo2 < Rfsm.Misc.pow2 s1 && hi2 >= 0 && hi2 < Rfsm.Misc.pow2 s1 -> ()  
     * (\* The very special case. We unify, [int<n>] with [int<lo:hi>] iff 
     *     - [n] and [lo] and [hi] are constants. 
     *     - the value of [lo] (resp. [hi]) is in [[0,...,2^n-1]] (assuming here unsigned ints) *\)  *)
    | _, _ ->
        raise (Type_conflict(loc,ty1,ty2))

and unify_size_value ~loc c (ty1,ty2) sv1 sv2 =
  match sv1, sv2 with
  | SzConst c1, SzConst c2 when c1 = c2 -> ()
  | SzParam i1, SzParam i2 when i1 = i2 -> ()  (* TO FIX : this should not occur after elaboration *)
  | SzParam _, SzConst _ -> ()  (* TO FIX: this too permissive - and  should not occur after elaboration, anyway *)
  | SzConst _, SzParam _ -> ()  (* TO FIX: this too permissive - and  should not occur after elaboration, anyway *)
  | _, _ -> raise (Type_conflict(loc,ty1,ty2))
  
and occur_check ~loc var ty =
  let rec test t =
    match type_repr t with
    | TyVar var' -> if var == var' then raise(Type_circularity(loc,TyVar var,ty))
    | TyArrow (ty1,ty2) -> test ty1; test ty2
    | TyProduct ts -> List.iter test ts
    | TyConstr(_, args, sz) -> List.iter test args
    | _ -> ()
  in test ty

and occur_check_size ~loc (ty1,ty2) var sz =
  let test s =
    match size_repr s with
    | SzVar var' ->
        if var == var' then raise(Type_circularity(loc,ty1,ty2))
    | _ ->
        ()
  in test sz

(* Printing  *)

let pp_var ~pfx fmt v = Format.fprintf fmt "%s%d" pfx v.stamp (* TODO: print as 'a, 'b, ... *)
let pp_tvar = pp_var ~pfx:"_"
let pp_svar = pp_var ~pfx:"#"

let rec pp_typ ?(abbrev=false) fmt t =
  let open Format in
  match real_type t with
  | TyVar v -> fprintf fmt "_%d" v.stamp
  | TyArrow (t1,t2) -> fprintf fmt "%a -> %a" (pp_typ ~abbrev) t1 (pp_typ ~abbrev) t2 
  | TyProduct [] -> fprintf fmt "<no_type>" 
  | TyProduct [t] -> if !print_full_types then fprintf fmt "(%a)" (pp_typ ~abbrev) t else (pp_typ ~abbrev) fmt t
  | TyProduct ts -> Rfsm.Ext.List.pp_h ~sep:"*" (pp_typ ~abbrev) fmt ts
  | TyConstr ("int",[],sz) -> pp_int_type fmt sz
  | TyConstr (c,[],sz) -> fprintf fmt "%s%a" c (pp_size c) sz
  | TyConstr (c,[t'],sz) -> fprintf fmt "%a %s%a" (pp_typ ~abbrev) t' c (pp_size c) sz
  | TyConstr (c,ts,sz) -> fprintf fmt " (%a) %s%a" (Rfsm.Ext.List.pp_h ~sep:"," (pp_typ ~abbrev)) ts c (pp_size c) sz
  | TyRecord (nm,fs) ->
     if abbrev
     then fprintf fmt "%s" nm
     else fprintf fmt "{%a}" (Rfsm.Ext.List.pp_h ~sep:"," (pp_rfield ~abbrev)) fs

and pp_int_type fmt sz =
  match real_size sz with
  | SzVal1 _ -> Format.fprintf fmt "uint%a" (pp_size "int") sz
  | SzSigned v -> Format.fprintf fmt "sint%a" (pp_size "int") (SzVal1 v)
  | _ -> Format.fprintf fmt "int%a" (pp_size "int") sz

and pp_rfield ~abbrev fmt (n,ty) = Format.fprintf fmt "%s: %a" n (pp_typ ~abbrev) ty

and pp_size c fmt sz = 
  let pp_siz_var fmt v = Format.fprintf fmt "_%d" v.stamp in (* TO FIX ? *) 
  let pp_siz_val fmt v = match v with
    | SzConst s -> Format.fprintf fmt "%d" s
    | SzParam i -> Format.fprintf fmt "%a" Rfsm.Ident.pp i in
  match c, real_size sz, !print_full_types with
  | _, SzNone, _ -> ()
  | "array", SzVar v, true -> Format.fprintf fmt "[%a]" pp_siz_var v
  | "array", SzVar v, false -> Format.fprintf fmt "[]"
  | "array", SzVal1 v, _ -> Format.fprintf fmt "[%a]" pp_siz_val v
  | "array", SzVal2 (v1,v2), _ -> Format.fprintf fmt "[%a][%a]" pp_siz_val v1 pp_siz_val v2
  | "int" , SzVar v, false -> ()
  | "int" , SzVar v, true -> Format.fprintf fmt "<%a>" pp_siz_var v
  | "int", SzVal1 v, _ -> Format.fprintf fmt "<%a>" pp_siz_val v
  | "int" , SzVal2 (v1,v2), _ -> Format.fprintf fmt "<%a:%a>" pp_siz_val v1 pp_siz_val v2
  | _, SzVar v, false -> ()
  | _, SzVar v, true -> Format.fprintf fmt "<%a>" pp_siz_var v
  | _ , SzVal1 v, _ 
  | _ , SzSigned v, _ -> Format.fprintf fmt "<%a>" pp_siz_val v
  | _ , SzVal2 (v1,v2), _ -> Format.fprintf fmt "<%a,%a>" pp_siz_val v1 pp_siz_val v2

let pp_typ_scheme fmt t =
  let open Format in
  set_print_full_types (); (* TO FIX ! *)
  begin match t.ts_tparams, t.ts_sparams with
  | [], [] ->
     fprintf fmt "@[<h>%a@]" (pp_typ ~abbrev:false) t.ts_body
  | _, _ ->
     fprintf fmt "@[<h>forall %a%a. %a@]"
       (Rfsm.Ext.List.pp_h ~sep:"," pp_tvar) t.ts_tparams
       (Rfsm.Ext.List.pp_h ~sep:"," pp_svar) t.ts_sparams
       (pp_typ ~abbrev:false) t.ts_body
  end;
  reset_print_full_types () (* TO FIX ! *)

