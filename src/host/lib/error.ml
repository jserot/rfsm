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

(**{1 Error handling} *)

let print_locations = ref true
  (* When false, the error messages do not give the location of the error. This is the case for the program
     fragments checked in server mode, whose locations do not refer to a source file *)

let pp_loc fmt loc = 
  if not !print_locations then ()
  (* else if !Options.gui then Format.fprintf fmt "* Where: \"%s\"\n* Reason: " (Location.text_of_location loc) *)
  else Location.pp_location fmt loc

(** Output signature of the functor {!Error.Make} *)
module type T = sig
  val message: exn -> int * string
    (** [message e] returns the exit code and the message describing exception [e] *)
  val handle: exn -> unit
    (** [handle e] prints the message describing exception [e] on [stderr] and exits with the corresponding code *)
end

module type PARSER = sig
  exception Error
end

module type LEXER = sig
  type lexical_error = Illegal_character
  exception Lexical_error of lexical_error * int * int
end

(** Building functor  *)
module Make (L: Host.T) (Lexer: LEXER) (Parser: PARSER) : T =
struct

let message e =
  let open Location in
  let open Format in
  match e with
    | Parser.Error ->
       let pos1 = Lexing.lexeme_start !input_lexbuf in
       let pos2 = Lexing.lexeme_end !input_lexbuf in
       let loc = Loc(!input_name,pos1, pos2) in
       1, asprintf "%aSyntax error\n" pp_loc loc
    | Lexer.Lexical_error(Lexer.Illegal_character, pos1, pos2) ->
       1, asprintf "%aIllegal character.\n" pp_loc (Loc(!input_name,pos1, pos2))
    | Ident.Undefined (what,loc,s) ->
       2, asprintf "%aUndefined %s: %a\n" pp_loc loc what Ident.pp s
    | Ident.Duplicate (what,loc,x) -> 
       2, asprintf "%aDuplicate %s: %a\n" pp_loc loc what Ident.pp x
    | L.Syntax.Invalid_symbol(x,loc,reason) ->
       2, asprintf "%aInvalid symbol reference: \"%a\" %s\n" pp_loc loc Ident.pp x reason
    | L.Typing.Duplicate_symbol (loc,s) -> 
       2, asprintf "%aThe symbol %a is already defined in this context\n" pp_loc loc Ident.pp s
    | L.Typing.Duplicate_state (loc,name) ->
       2, asprintf "%aDuplicate state name: %a\n" pp_loc loc Ident.pp name
    | L.Typing.Invalid_state (loc,name) ->
       2, asprintf "%aNo state named %a\n" pp_loc loc Ident.pp name
    | L.Typing.Illegal_inst loc ->
       2, asprintf "%aCannot instantiate model: formal and actual parameters do not match\n" pp_loc loc
    | L.Typing.No_event_input loc ->
       2, asprintf "%aThere must be at least one input with type event for this model\n" pp_loc loc
    | L.Typing.Illegal_state_output (loc,q,o) ->
       2, asprintf "%aIllegal valuation for output %a in state %a\n" pp_loc loc Ident.pp o Ident.pp q
    | L.Typing.Type_mismatch (loc,t,t') ->
       2, asprintf "%aType mismatch: the expected type here was %s, not %a\n" pp_loc loc t L.Typing.HostSyntax.pp_typ t'
    | L.Dynamic.Illegal_stimulus_value loc ->
       2, asprintf "%aIllegal stimulus value\n" pp_loc loc
    | L.Dynamic.Non_deterministic_transition (f, t, ts) ->
       2, asprintf "Error when simulating FSM %s: non deterministic transitions found at t=%d: %a\n" 
            f t (Ext.List.pp_v L.Syntax.ppf_transition) ts
    | L.Guest.Value.Unsupported_vcd v ->
       2, asprintf "No VCD conversion for value %a\n" L.Guest.Value.pp v
    | L.Guest.Static.Non_static_value e ->
       2, asprintf "%aThis expression cannot be statically evaluated\n" pp_loc e.Annot.loc
    | L.Vcd.Unsupported (ty,v) ->
       2, asprintf "No representation for VCD type/value: %a:%a\n" Vcd_types.pp_vcd_typ ty Vcd_types.pp_vcd_value v
    | L.Systemc.Invalid_output_assign (id,loc) ->
       2, asprintf "%aSystemC backend; cannot assign non-scalar output %s\n" pp_loc loc id
    | L.Vhdl.Invalid_output_assign (id,loc) ->
       2, asprintf "%aVHDL backend; cannot assign non-scalar output %s\n" pp_loc loc id
    | Misc.No_testbench ->
       1, asprintf "No testbench to simulate.\n"
    | Misc.Not_implemented msg ->
       22, asprintf "Not implemented: %s.\n" msg
    | Misc.Fatal_error msg ->
       23, asprintf "Internal error: %s.\n" msg
    | Sys_error msg ->
       21, asprintf "Input/output error: %s.\n" msg
    | Sys.Break -> 20, ""
    | End_of_file -> 0, ""
    | e ->
       L.Guest.Error.message e

let handle e =
  if !Options.dump_backtrace then Printexc.print_backtrace stderr;
  let code, msg = message e in
  prerr_string msg;
  flush stderr;
  exit code

end
