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

(** Handling of guest specific errors *)

module Location = Rfsm.Location

let message e =
  let open Format in
  let open Rfsm.Error in
  match e with
  | Builtins.Unknown_value -> 
      2, asprintf "Cannot operate on undefined values\n"
  | Types.Type_circularity (loc,ty,ty')
  | Typing.Type_conflict (loc,ty,ty')
  | Types.Type_conflict (loc,ty,ty') ->
      2, asprintf "%aTyping error: cannot unify types %a and %a\n"
           pp_loc loc (Types.pp_typ ~abbrev:false) ty (Types.pp_typ ~abbrev:false) ty'
  | Typing.Illegal_cast e -> 
      2, asprintf "%aIllegal cast\n" pp_loc e.Rfsm.Annot.loc
  | Typing.Illegal_size (loc,what) -> 
      2, asprintf "%aInvalid size annotation: %s\n" pp_loc loc what
  | Typing.Illegal_expr (loc,what) -> 
      2, asprintf "%aIllegal expression: %s\n" pp_loc loc what
  | Syntax.Invalid_parameter (loc,p) -> 
      2, asprintf "%aInvalid type parameter : %a. Should be an constant integer expression\n" pp_loc loc Rfsm.Ident.pp p
  | Eval.Uninitialized (what,loc) -> 
     if loc = Location.no_location then 2, asprintf "Uninitialized value: %s\n" what
     else 2, asprintf "%aUninitialized value: %s\n" pp_loc loc what
  | Eval.Out_of_bound (loc,i,lo,hi) -> 
      2, asprintf "%aIndex out of bounds (%d not in [%d,%d])\n" pp_loc loc i lo hi
  | Eval.Out_of_range (loc,v,lo,hi) -> 
      2, asprintf "%aValue out of range (%d not in [%d,%d])\n" pp_loc loc v lo hi
  | Eval.Division_by_zero loc -> 
      2, asprintf "%aDivision by zero\n" pp_loc loc
  | Eval.Invalid_bit_range (loc,hi,lo,n) -> 
      2, asprintf "%aInvalid bit range [%d:%d] (should verify 0 <= lo <= hi <= %d)\n" pp_loc loc hi lo (n-1)
  | Eval.Illegal_application e -> 
      2, asprintf "%aIllegal application\n" pp_loc e.Rfsm.Annot.loc
  | Ctask.Unsupported_type t ->
      2, asprintf "CTask backend: unsupported type: %a\n" (Types.pp_typ ~abbrev:false) t
  | Systemc.Unsupported_type t ->
      2, asprintf "SystemC backend: unsupported type: %a\n" (Types.pp_typ ~abbrev:false) t
  | Systemc.Unsupported_expr e ->
      2, asprintf "%aSystemC backend: unsupported expression\n" pp_loc e.Rfsm.Annot.loc
  | Systemc.Unsupported_value v ->
      2, asprintf "SystemC backend: unsupported value: %a\n" Value.pp v
  | Vhdl.Unsupported_type t ->
      2, asprintf "VHDL backend: unsupported type: %a\n" (Types.pp_typ ~abbrev:false) t
  | Vhdl.Unsupported_expr e ->
      2, asprintf "%aVHDL backend: unsupported expression\n" pp_loc e.Rfsm.Annot.loc
  | Vhdl.Illegal_cast e ->
      2, asprintf "%aVHDL backend: illegal cast\n" pp_loc e.Rfsm.Annot.loc
  | e ->
     100, asprintf "Internal error: %s.\n" (Printexc.to_string e)

let handle e =
  let code, msg = message e in
  prerr_string msg;
  flush stderr;
  exit code
