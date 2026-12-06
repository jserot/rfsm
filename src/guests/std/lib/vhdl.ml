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

open Format 

module Syntax = Syntax
module Static = Static

type value = Value.t

exception Unsupported_type of Syntax.Types.typ
exception Unsupported_expr of Syntax.expr
exception Illegal_cast of Syntax.expr

let rec vhdl_type_of t =
  let open Rfsm.Vhdl_types in
  match Types.real_type t with 
    | Types.TyConstr ("event",[],_) -> Std_logic
    | Types.TyConstr ("bool",[],_) -> if cfg.vhdl_bool_as_bool then Boolean else Std_logic
    | Types.TyConstr ("float",[],_) -> Real
    | Types.TyConstr ("char",[],_) -> Char
    | Types.TyConstr ("int",[],SzVal1 (SzConst sz)) -> Unsigned sz
    | Types.TyConstr ("int",[],SzSigned (SzConst sz)) -> Signed sz
    | Types.TyConstr ("int",[],SzVal2 (SzConst lo, SzConst hi)) -> Integer (Some (lo,hi))
    | TyConstr ("int",[],_) ->
       Integer None
    | TyConstr (c,[],_) -> Enum (c,[]) (* TO FIX - add ctors ? *)
    | TyConstr ("array",[t'],SzVal1 (SzConst sz)) -> Array (sz, vhdl_type_of t')
    | TyRecord (nm, fs) ->
       Record (nm, List.map (function (n,ty) -> n, vhdl_type_of ty) fs)
    | _ -> raise (Unsupported_type t)

let pp_op fmt op = 
  fprintf fmt "%s"
  (match op.Rfsm.Ident.id with
    "=" -> " = "
  | "!=" -> " /= "
  | "%" -> " rem " (* C semantics : the sign of the result is the one of the dividend *)
  | "+." -> "+" 
  | "-." -> "-" 
  | "*." -> "*" 
  | "/." -> "/" 
  | "&" -> " and " 
  | "|" -> " or " 
  | "^" -> " xor " 
  | op ->  op)

let pp_ident = Rfsm.Ident.pp 

let rec pp_expr fmt e = 
  let open Rfsm.Vhdl_types in
  let open Format in
  let rec pp level fmt e = match e.Syntax.Annot.desc, vhdl_type_of e.Syntax.Annot.typ with
    | Syntax.EVar n, _ ->  pp_ident fmt n
    (* | Syntax.EInt n, Unsigned 1 -> fprintf fmt "'%d'" n *)
    | Syntax.EInt n, Unsigned s ->
       if n >= 0 && n < 1 lsl s then fprintf fmt "to_unsigned(%d,%d)" n s
       else fprintf fmt "conv_unsigned(%d,%d)" n s (* Out of range : truncated *)
    | Syntax.EInt n, Signed s ->
       if n >= -(1 lsl (s-1)) && n < 1 lsl (s-1) then fprintf fmt "to_signed(%d,%d)" n s
       else fprintf fmt "conv_signed(%d,%d)" n s (* Out of range : truncated *)
    | Syntax.EInt n, Boolean -> pp_bool fmt (n > 0)
    | Syntax.EInt n, Std_logic -> pp_bool fmt (n > 0)
    | Syntax.EInt n, _ -> fprintf fmt "%d" n
    | Syntax.EBool c, _ -> pp_bool fmt c
    | Syntax.EFloat c, _ -> pp_float fmt c
    | Syntax.EChar c, _ -> pp_char fmt c
    | Syntax.EFapp (op,[e]), Unsigned _ when op.Rfsm.Ident.id = "~-" ->
       fprintf fmt "(0 - %a)" (pp (level+1)) e (* No unary minus for [unsigned] in numeric_std *)
    | Syntax.EFapp (op,[e]), _ when List.mem op.Rfsm.Ident.id ["~-";"~-."]-> fprintf fmt "-%a" (pp (level+1)) e
    | Syntax.EFapp (f,es), _ -> fprintf fmt "%a(%a)" pp_ident f (Rfsm.Ext.List.pp_h ~sep:"," (pp level)) es
    | Syntax.EBinop (Rfsm.Ident.{id=">>";_},e1,e2), _ ->
       fprintf fmt "shift_right(%a,%a)" (pp (level+1)) e1 pp_int_expr e2
    | Syntax.EBinop (Rfsm.Ident.{id="<<";_},e1,e2), _ -> 
       fprintf fmt "shift_left(%a,%a)" (pp (level+1)) e1 pp_int_expr e2
    | Syntax.EBinop (op,e1,e2), _ when is_comparison op -> 
       fprintf fmt "%s%a%a%a%s"
         (paren level "(") (pp_comparand level e2) e1 pp_op op (pp_comparand level e1) e2 (paren level ")")
    | Syntax.EBinop (op,e1,e2), _ -> 
       begin match op.Rfsm.Ident.id, vhdl_type_of e1.Rfsm.Annot.typ, vhdl_type_of e2.Rfsm.Annot.typ with
       | "*", Signed _, _
       | "*", Unsigned _, _
       | "*", _, Unsigned _
       | "*", _, Signed _ ->  fprintf fmt "mul(%a,%a)" (pp (level+1)) e1 (pp (level+1)) e2
       | _, _, _ -> fprintf fmt "%s%a%a%a%s" (paren level "(") (pp (level+1)) e1 pp_op op (pp (level+1)) e2 (paren level ")")
       end
    | Syntax.ECon0 c, _ -> pp_enum fmt c
    | Syntax.EIndexed (a,i), Unsigned _
    | Syntax.EIndexed (a,i), Signed _ ->
        fprintf fmt "unsigned(%a(%a downto %a))" pp_ident a pp_int_expr i pp_int_expr i
     (* This a hack to handle assignations of the form [r := v(i)] where [v] has type [Unsigned n]
        and [r] has type [Unsigned 1]. Translating this as [r := v(i) ] does not work because [v(i)]
         should have type [std_logic] in this case... *)
    | Syntax.EIndexed (a,i), _ -> fprintf fmt "%a(%a)" pp_ident a pp_int_expr i
    | Syntax.ERanged (a,hi,lo), Unsigned n when not (is_constant_range (hi,lo)) ->
       (* With non-constant bounds, the extracted value has type [uint<n>] ([n] being the size of [a]) *)
       fprintf fmt "resize(unsigned(%a(%a)),%d)" pp_ident a pp_range (hi,lo) n
    | Syntax.ERanged (a,hi,lo), _ -> fprintf fmt "unsigned(%a(%a))" pp_ident a pp_range (hi,lo)
    | Syntax.ECond (e1,e2,e3), _ -> fprintf fmt "cond(%a,%a,%a)" (pp (level+1)) e1 (pp (level+1)) e2 (pp (level+1)) e3
    | Syntax.EArrExt vs, _ -> fprintf fmt "(%a)" (Rfsm.Ext.List.pp_h ~sep:"," (pp level)) vs
    | Syntax.ERecord (r,f), _ -> fprintf fmt "%a.%s" pp_ident r f 
    | Syntax.ERecordExt vs, _ -> fprintf fmt "(%a)" (Rfsm.Ext.List.pp_h ~sep:"," (pp level)) (List.map snd vs)
    | Syntax.ECast (e,te), _ -> pp_cast fmt (e,te)
  and pp_comparand level e' fmt e =
    (* Printing operand [e] of a comparison whose other operand is [e'] *)
    match e.Syntax.Annot.desc, vhdl_type_of e.Syntax.Annot.typ, vhdl_type_of e'.Syntax.Annot.typ with
    | Syntax.EInt n, (Unsigned _ | Signed _), _ ->
       fprintf fmt "%d" n (* Compared as integers, without truncation, using numeric_std *)
    | _, (Unsigned _ | Signed _), Integer _ ->
       fprintf fmt "to_integer(%a)" (pp (level+1)) e (* Implicit conversion to [int] *)
    | _, _, _ ->
       pp (level+1) fmt e
  and paren level p = if level > 0 then p else "" in
  pp 0 fmt e

and is_comparison op = List.mem op.Rfsm.Ident.id ["="; "!="; "<"; ">"; "<="; ">="]

and is_constant_range (hi,lo) = 
  match hi.Rfsm.Annot.desc, lo.Rfsm.Annot.desc with
  | Syntax.EInt _, Syntax.EInt _ -> true
  | _, _ -> false

and pp_int_expr fmt e = match e.Rfsm.Annot.desc, vhdl_type_of e.Rfsm.Annot.typ with
    Syntax.EInt n, _ -> fprintf fmt "%d" n
  | _, Integer _ -> pp_expr fmt e
  | _, _ -> fprintf fmt "to_integer(%a)" pp_expr e

and pp_float fmt x = fprintf fmt "%E" x

and pp_bool fmt b = match Rfsm.Vhdl_types.cfg.vhdl_bool_as_bool, b with
  | true, _ -> fprintf fmt "%b" b
  | false, true -> fprintf fmt "'1'"
  | false, false -> fprintf fmt "'0'"
                  
and pp_char fmt c = fprintf fmt "'%c'" c

and pp_enum fmt id = fprintf fmt "%s%a" Rfsm.Vhdl_types.cfg.vhdl_enum_prefix pp_ident id

and pp_range fmt (hi,lo) =
  match hi.Rfsm.Annot.desc, lo.Rfsm.Annot.desc with
  | Syntax.EInt n1, Syntax.EInt n2 when n1=n2 -> fprintf fmt "%a" pp_int_expr hi  (* Special case *)
  | Syntax.EVar v1, Syntax.EVar v2 when v1=v2 -> fprintf fmt "%a" pp_int_expr hi  (* Special case *)
  | _, _ -> fprintf fmt "%a downto %a" pp_int_expr hi pp_int_expr lo

and pp_cast fmt (e,te) = 
  let open Format in
  match vhdl_type_of e.Rfsm.Annot.typ, vhdl_type_of te.Rfsm.Annot.typ with
  | t, t' when t=t' -> pp_expr fmt e
  | (Integer _ | Unsigned _ | Signed _ | Boolean), Unsigned n ->
     fprintf fmt "conv_unsigned(%a,%d)" pp_expr e n (* Truncation to [n] bits (see rfsm.vhd) *)
  | (Integer _ | Unsigned _ | Signed _ | Boolean), Signed n ->
     fprintf fmt "conv_signed(%a,%d)" pp_expr e n (* Truncation to [n] bits (see rfsm.vhd) *)
  | Integer _, Boolean -> fprintf fmt "to_bool(%a)" pp_expr e
  | Unsigned _, Boolean -> fprintf fmt "to_bool(%a)" pp_expr e
  | Unsigned _, Integer _ -> fprintf fmt "to_integer(%a)" pp_expr e
  | Signed _, Boolean -> fprintf fmt "to_bool(%a)" pp_expr e
  | Signed _, Integer _ -> fprintf fmt "to_integer(%a)" pp_expr e
  | Integer _, Integer _ -> fprintf fmt "%a" pp_expr e
  | Integer _, Char -> fprintf fmt "to_char(%a)" pp_expr e
  | Unsigned _, Char -> fprintf fmt "to_char(%a)" pp_expr e
  | Char, Integer _ -> fprintf fmt "to_integer(%a)" pp_expr e
  | Char, Unsigned n -> fprintf fmt "conv_unsigned(%a,%d)" pp_expr e n
  | Integer _, Std_logic ->  fprintf fmt "to_stdlogic(%a)" pp_expr e
  | _, _ -> raise (Illegal_cast e)

let rec pp_lval_desc fmt (l,ty) =
  let open Rfsm.Vhdl_types in
  match l, vhdl_type_of ty with 
  | Syntax.LvalVar v, _ -> fprintf fmt "%a" pp_ident v
  | Syntax.LvalIndex (a,i), Unsigned _ ->
     fprintf fmt "%a(%a downto %a)" pp_ident a pp_int_expr i pp_int_expr i
     (* This a hack to handle assignations of the form [v(i) := e] where [v] has type [Unsigned n]
        and [e] has type [Unsigned 1]. Translating this as [v(i) := e] does not work because [e]
         should have type [std_logic] in this case... *)
  | Syntax.LvalIndex (a,i), _ ->
     fprintf fmt "%a(%a)" pp_ident a pp_int_expr i
  | Syntax.LvalRange (a,hi,lo), _ -> fprintf fmt "%a(%a)" pp_ident a pp_range (hi,lo)
  | Syntax.LvalRField (r,f), _ -> fprintf fmt "%a.%s" pp_ident r f
and pp_lval fmt l = pp_lval_desc fmt (l.Rfsm.Annot.desc,l.Rfsm.Annot.typ)

let pp_assign_rhs fmt (ty_base,l,e) =
  (* Printing expression [e] when assigned to [l], [ty_base] being the type of the variable designated by [l] *)
  let open Rfsm.Vhdl_types in
  let pp_slice_rhs fmt (hi,lo) = (* Assignment to a bit range of a [uint<n>] or a [sint<n>] *)
    let pp_rhs fmt e = 
      if is_constant_range (hi,lo) then pp_expr fmt e
      else fprintf fmt "resize(%a,%a-%a+1)" pp_expr e pp_int_expr hi pp_int_expr lo in
    match vhdl_type_of ty_base with
    | Signed _ -> fprintf fmt "signed(%a)" pp_rhs e (* A slice of a [signed] value is [signed] *)
    | _ -> pp_rhs fmt e in
  let ty_l = match l.Rfsm.Annot.desc with
    | Syntax.LvalVar _ -> ty_base (* The type of simple lvals is not always set (ex: lvals built for state outputs) *)
    | _ -> l.Rfsm.Annot.typ in
  match l.Rfsm.Annot.desc, vhdl_type_of ty_base, vhdl_type_of ty_l, vhdl_type_of e.Rfsm.Annot.typ with
  | Syntax.LvalIndex (_,i), (Unsigned _ | Signed _), _, _ -> pp_slice_rhs fmt (i,i)
  | Syntax.LvalRange (_,hi,lo), (Unsigned _ | Signed _), _, _ -> pp_slice_rhs fmt (hi,lo)
  | _, _, Integer _, (Unsigned _ | Signed _) -> fprintf fmt "to_integer(%a)" pp_expr e (* Implicit conversion to [int] *)
  | _, _, _, _ -> pp_expr fmt e

let rec pp_value fmt (v,ty) =
  let open Rfsm.Vhdl_types in
  match v, ty with
    Value.Val_int (i,_), Unsigned n -> fprintf fmt "to_unsigned(%d,%d)" i n
  | Value.Val_int (i,_), Signed n -> fprintf fmt "to_signed(%d,%d)" i n
  | Value.Val_int (i,_), Std_logic -> fprintf fmt "'%d'" i
  | Value.Val_int (i,_), Integer _ -> fprintf fmt "%d" i
  | Value.Val_int (i,_), Boolean -> pp_bool fmt (i > 0)
  | Value.Val_int (i,_), Real -> fprintf fmt "%d.0" i
  | Value.Val_int (i,_), _ -> fprintf fmt "%d" i
  | Value.Val_float f, _ -> pp_float fmt f
  | Value.Val_char f, _ -> pp_char fmt f
  | Value.Val_bool b, _ -> pp_bool fmt b
  | Value.Val_enum s, _ -> fprintf fmt "%s%s" Rfsm.Vhdl_types.cfg.vhdl_enum_prefix s
  | Value.Val_fn _, _ -> Rfsm.Misc.not_implemented "Guest.VHDL: translation of function value"
  | Value.Val_unknown, _ -> fprintf fmt "<unknown>"
  | Value.Val_array vs, Array (n,t') ->
     let pp_value' fmt v = pp_value fmt (v,t') in
     fprintf fmt "(%a)" (Rfsm.Ext.List.pp_h ~sep:"," pp_value') (Array.to_list vs)
  | Value.Val_record fs, Record (_,ts) ->
     let pp_value' fmt (v,t) = pp_value fmt (v,t) in
     fprintf fmt "(%a)"
       (Rfsm.Ext.List.pp_h ~sep:"," pp_value') (List.map2 (fun (_,v) (_,t) -> v,t) fs ts)
  | _, _ ->
     Rfsm.Misc.fatal_error "Guest.Vhdl.pp_value"

let pp_enum_type_defn fmt (name,ctors) = 
  let pp_ctor fmt c = fprintf fmt "%s%s" Rfsm.Vhdl_types.cfg.vhdl_enum_prefix c in
  fprintf fmt "  type %a is (%a);\n" pp_ident name (Rfsm.Ext.List.pp_h ~sep:"," pp_ctor) ctors

let pp_typ fmt ~type_mark t = Rfsm.Vhdl_types.pp ~type_mark fmt (vhdl_type_of t)
let pp_type_expr fmt ~type_mark te = pp_typ fmt ~type_mark te.Rfsm.Annot.typ
let pp_full_type_expr fmt t = pp_type_expr fmt ~type_mark:Rfsm.Vhdl_types.TM_Full t

let pp_record_type_defn fmt (name,fields) = 
  fprintf fmt "  type %a is record\n" pp_ident name;
  List.iter
    (function (n,t) -> fprintf fmt "    %s: %a;\n" n pp_full_type_expr t)
    fields;
  fprintf fmt "  end record;\n"

let rec pp_type_decl_desc fmt td = 
  match td with
  | Syntax.TD_Enum (name,ctors) -> pp_enum_type_defn fmt (name,ctors)
  | Syntax.TD_Record (name,fields) -> pp_record_type_defn fmt (name,fields)
  | Syntax.TD_Alias (name,t) ->
     fprintf fmt "  %s %a is %a;" (if Syntax.is_array_type t then "type" else "subtype") pp_ident name pp_full_type_expr t
and pp_type_decl fmt td = Format.fprintf fmt "%a@." pp_type_decl_desc td.Syntax.Annot.desc

let pp_type_fns_intf fmt td =
  match td.Rfsm.Annot.desc with
  | Syntax.TD_Enum (name,_)
  | Syntax.TD_Record (name,_) ->
     fprintf fmt "  function cond(e1: boolean; e2: %a; e3: %a) return %a;\n"
       pp_ident name pp_ident name pp_ident name
  | Syntax.TD_Alias (name,t) -> ()

let pp_type_fns_impl fmt td =
  match td.Rfsm.Annot.desc with
  | Syntax.TD_Enum (name,_)
  | Syntax.TD_Record (name,_) ->
       fprintf fmt "function cond(e1: boolean; e2: %a; e3: %a) return %a is\n"
         pp_ident name pp_ident name pp_ident name;
       fprintf fmt "  begin\n";
       fprintf fmt "    if e1 then return e2; else return e3; end if;\n";
       fprintf fmt "  end;\n"
  | Syntax.TD_Alias (name,t) -> ()

let pp_array_type_decl fmt te =
  match te.Rfsm.Annot.typ with
  | Types.TyConstr ("array",[t'],(SzVal1 (SzConst sz))) as t -> 
     let open Rfsm.Vhdl_types in
     let pp_typ = pp_typ ~type_mark:TM_Abbr in
     fprintf fmt "  type %a is array (0 to %d) of %a;\n" pp_typ t (sz-1) pp_typ t'
  | _ -> ()

let allowed_shared_type ty = 
  match ty with 
    | Types.TyConstr ("int",[],_)
    | Types.TyConstr ("bool",[],_)
    | Types.TyConstr ("float",[],_)
    | Types.TyConstr ("char",[],_)
    | Types.TyRecord _ -> true
    | _ -> false
