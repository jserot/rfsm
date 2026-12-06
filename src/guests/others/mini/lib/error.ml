(* The implementation defined in this file should match the signature [Guest.ERROR]  specified in ../../../host/lib/guest.ml *)

module Location = Rfsm.Location
                
let message e =
  let buf = Buffer.create 128 in
  let ppf = Format.formatter_of_buffer buf in
  let code =
    let open Format in
    let pp_loc = Location.pp_location in
    let pp_typ = Types.pp_typ ~abbrev:false in
    match e with
    | Typing.Type_conflict (loc,ty,ty') ->
        fprintf ppf "%aTyping error: cannot unify types %a and %a\n"
          pp_loc loc pp_typ ty pp_typ ty'; 2
    | Eval.Uninitialized loc -> 
        fprintf ppf "%aUninitialized value\n" pp_loc loc; 2
    | Vhdl.Unsupported_type t ->
        fprintf ppf "VHDL backend: unsupported type: %a\n" pp_typ t; 2
    | Vhdl.Unsupported_value v ->
        fprintf ppf "VHDL backend: unsupported value: %a\n" Value.pp v; 2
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
