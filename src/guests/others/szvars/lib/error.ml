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
  let buf = Buffer.create 128 in
  let ppf = Format.formatter_of_buffer buf in
  let code =
    let open Format in
    let pp_loc = Location.pp_location in
    match e with
    | Builtins.Unknown_value -> 
        fprintf ppf "Cannot operate o undefined values\n"; 2
    | Types.Type_circularity (loc,ty,ty')
    | Types.Type_conflict (loc,ty,ty') ->
        fprintf ppf "%aTyping error: cannot unify types %a and %a\n"
          pp_loc loc (Types.pp_typ ~abbrev:false) ty (Types.pp_typ ~abbrev:false) ty'; 2
    | Typing.Illegal_cast e -> 
        fprintf ppf "%aIllegal cast\n" pp_loc e.Rfsm.Annot.loc; 2
    | Typing.Illegal_expr (loc,what) -> 
        fprintf ppf "%aIllegal expression: %s\n" pp_loc loc what; 2
    | Eval.Uninitialized (what,loc) -> 
       if loc = Location.no_location then fprintf ppf "Uninitialized value: %s\n" what
       else fprintf ppf "%aUninitialized value: %s\n" pp_loc loc what; 
       2
    | Eval.Out_of_bound (loc,i,lo,hi) -> 
        fprintf ppf "%aOut of bound array access (%d not in [%d,%d])\n" pp_loc loc i lo hi; 2
    | Eval.Illegal_application e -> 
        fprintf ppf "%aIllegal application\n" pp_loc e.Rfsm.Annot.loc; 2
    | Ctask.Unsupported_type t ->
        fprintf ppf "CTask backend: unsupported type: %a\n" (Types.pp_typ ~abbrev:false) t; 2
    | Systemc.Unsupported_type t ->
        fprintf ppf "SystemC backend: unsupported type: %a\n" (Types.pp_typ ~abbrev:false) t; 2
    | Systemc.Unsupported_expr e ->
        fprintf ppf "%aSystemC backend: unsupported expression\n" pp_loc e.Rfsm.Annot.loc; 2
    | Systemc.Unsupported_value v ->
        fprintf ppf "SystemC backend: unsupported value: %a\n" Value.pp v; 2
    | Vhdl.Unsupported_type t ->
        fprintf ppf "VHDL backend: unsupported type: %a\n" (Types.pp_typ ~abbrev:false) t; 2
    | Vhdl.Unsupported_expr e ->
        fprintf ppf "%aVHDL backend: unsupported expression\n" pp_loc e.Rfsm.Annot.loc; 2
    | Vhdl.Illegal_cast e ->
        fprintf ppf "%aVHDL backend: illegal cast\n" pp_loc e.Rfsm.Annot.loc; 2
    | e ->
       fprintf ppf "Internal error: %s.\n" (Printexc.to_string e);
       100
  in
  Format.pp_print_flush ppf ();
  code, Buffer.contents buf

let handle e =
  let code, msg = message e in
  prerr_string msg;
  flush stderr;
  exit code
