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

let print_int_size = ref false (* For debug only *)

type int_kind = (** The four kinds of integers *)
  | Unsized             (** [int] *)
  | Unsigned of int     (** [uint<n>] *)
  | Signed of int       (** [sint<n>] *)
  | Ranged of int * int (** [int<lo:hi>] *)

type t =
  | Val_int of int * int_kind (** Value, kind *)
  | Val_bool of bool
  | Val_float of float
  | Val_char of char
  | Val_array of t array
  | Val_enum of string
  | Val_fn of string list * Syntax.expr   (** Args, body *)
  | Val_record of (string * t) list  (** (Field name, value) list *)
  | Val_unknown

type typ = Types.typ
         
let rec default_value ty = match ty with
  | Types.TyConstr ("array", [t'], SzVal1 (SzConst sz)) ->
     (* The initial value of an array is not "undefined" but an _array_ of undefined value *)
       Val_array (Array.make sz (default_value t'))
  | Types.TyConstr ("array", _, _) ->
     Rfsm.Misc.fatal_error "Guest.Value.default_value: cannot initialize unsized array"
  | Types.TyRecord (_, fs) ->
     (* The initial value of a record is not "undefined" but a _record_ of undefined value *)
     Val_record (List.map (fun (f,ty) -> f, default_value ty) fs)
  | _ -> Val_unknown

let int_kind_of_type ty = 
  match Types.real_type ty with
  | Types.TyConstr ("int", [], SzVal1 (SzConst n)) -> Unsigned n
  | Types.TyConstr ("int", [], SzSigned (SzConst n)) -> Signed n
  | Types.TyConstr ("int", [], SzVal2 (SzConst lo, SzConst hi)) -> Ranged (lo,hi)
  | _ -> Unsized (* Including integer constants whose type has not been fixed by the context *)

let is_int_type ty = 
  match Types.real_type ty with
  | Types.TyConstr ("int", [], _) -> true
  | _ -> false

let wrap kind x = 
  (* [wrap kind x] brings back [x] to the range of values of type [uint<n>] (resp. [sint<n>]) if [kind] is
     [Unsigned n] (resp. [Signed n]) by keeping its [n] lower order bits. Returns [x] unchanged otherwise *)
  match kind with
  | Unsigned n when n < Sys.int_size -> x land ((1 lsl n) - 1)
  | Signed n when n < Sys.int_size ->
     let m = x land ((1 lsl n) - 1) in
     if m >= 1 lsl (n-1) then m - (1 lsl n) else m
  | _ -> x

let bit_width kind = 
  (* Number of bits used to represent a value of the given kind ([None] for [int]) *)
  match kind with
  | Unsized -> None
  | Unsigned n | Signed n -> Some n
  | Ranged (lo,hi) -> (* The width is the one needed to represent the bounds *)
     let rec bit_size n = if n = 0 then 0 else 1 + bit_size (n/2) in
     Some (if lo >= 0 then max 1 (bit_size hi) else 1 + bit_size (max (-lo-1) hi)) (* Two's complement *)

exception Unsupported_vcd of t

let flatten ~base v = 
  match v with
  | Val_record vs ->
     List.map (fun (f,v) -> Rfsm.Ident.upd_id (fun id -> id ^ "." ^ f) base, v) vs
  | _ ->
     [base, v]
                           
let vcd_type v = match v with
  | Val_int (_,k) -> Rfsm.Vcd_types.TyInt (bit_width k)
  | Val_bool _ -> Rfsm.Vcd_types.TyBool
  | Val_float _ -> Rfsm.Vcd_types.TyFloat
  | Val_char _ -> Rfsm.Vcd_types.TyChar
  | Val_enum _ -> Rfsm.Vcd_types.TyString
  | _ -> raise (Unsupported_vcd v)

let vcd_value v = match v with
  | Val_int (v,_) -> Rfsm.Vcd_types.Val_int v
  | Val_bool v -> Rfsm.Vcd_types.Val_bool v
  | Val_float v -> Rfsm.Vcd_types.Val_float v
  | Val_enum c -> Rfsm.Vcd_types.Val_string c
  | Val_char c -> Rfsm.Vcd_types.Val_char c
  | _ -> raise (Unsupported_vcd v)

let rec pp fmt v = 
  let open Format in
  let pp_rfield fmt (f,v) = fprintf fmt "%s=%a" f pp v in
  let pp_int_size fmt k =
    if !print_int_size then match k with
      | Unsized -> ()
      | Unsigned n -> fprintf fmt "<u%d>" n
      | Signed n -> fprintf fmt "<s%d>" n
      | Ranged (lo,hi) -> fprintf fmt "<%d:%d>" lo hi in
  match v with
  | Val_int (v,sz) -> fprintf fmt "%d%a" v pp_int_size sz
  | Val_bool v -> fprintf fmt "%b" v
  | Val_float v -> fprintf fmt "%.8f" v
  | Val_char c -> fprintf fmt "'%c'" c
  | Val_array vs -> fprintf fmt "[%a]" (Rfsm.Ext.List.pp_h ~sep:"," pp) (Array.to_list vs)
  | Val_enum c -> fprintf fmt "%s" c
  | Val_fn _ -> fprintf fmt "<fun>"
  | Val_record fs -> fprintf fmt "{%a}" (Rfsm.Ext.List.pp_h ~sep:";" pp_rfield) fs
  | Val_unknown -> fprintf fmt "?"

