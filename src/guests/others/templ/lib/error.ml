(* Template for defining the guest language error handling mechanism *)
(* The implementation defined in this file should match the signature [Guest.ERROR]  specified in ../../../host/lib/guest.ml *)

let message e = (* TO BE WRITTEN. Should return the exit code and the message describing exception [e] *)

let handle e =
  let code, msg = message e in
  prerr_string msg;
  flush stderr;
  exit code
