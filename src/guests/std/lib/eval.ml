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
module Value = Value

module Annot = Rfsm.Annot
module Env = Rfsm.Env
module Location = Rfsm.Location

open Value

type env = Value.t Env.t

exception Illegal_expr of Syntax.expr

let mk_env () = Env.empty 

let pp_env fmt env = 
  Format.fprintf fmt "%a\n" (Env.pp ~sep:"=" Value.pp) env

exception Uninitialized of string * Location.t
exception Out_of_bound of Location.t * int * int * int
exception Illegal_application of Syntax.expr
exception Out_of_range of Location.t * int * int * int (* value, lower bound, upper bound *)
exception Division_by_zero of Location.t
exception Invalid_bit_range of Location.t * int * int * int (* hi, lo, size *)

(* Conversion of integer values *)

let convert_int ~loc kind x = 
  (* [convert_int ~loc kind x] returns the value obtained by converting the integer [x] to the integer type described
     by [kind] : truncation to [n] bits for [uint<n>] and [sint<n>], check for [int<lo:hi>], none for [int] *)
  match kind with
  | Ranged (lo,hi) when x < lo || x > hi -> raise (Out_of_range (loc,x,lo,hi))
  | _ -> wrap kind x

let conv_value lval v = 
  (* [conv_value lval v] returns the value actually stored when assigning value [v] to [lval]. If [lval] has an
     integer type, this value is converted to this type (an [int] lval accepting values of any integer kind
     unchanged). If the type of [lval] is not known (this is the case for input stimuli), [v] is converted to its own
     integer type (for example, the stimulus 9 given to an input of type [uint<3>] gives the value 1). *)
  match v with
  | Val_int (x,k) -> 
     let k' = if Value.is_int_type lval.Annot.typ then Value.int_kind_of_type lval.Annot.typ else k in
     Val_int (convert_int ~loc:lval.Annot.loc k' x, k')
  | _ -> v

let int_result e v = 
  (* The result of an integer operation of type [uint<n>] or [sint<n>] is brought back to [n] bits *)
  match v with
  | Val_int (x,_) -> let k = Value.int_kind_of_type e.Annot.typ in Val_int (wrap k x, k)
  | _ -> v

let get_bits ~hi ~lo x = (x asr lo) land ((1 lsl (hi-lo+1)) - 1)

let set_bits ~hi ~lo ~dst v =
  let msk = ((1 lsl (hi-lo+1)) - 1) lsl lo in
  (dst land (lnot msk)) lor ((v lsl lo) land msk)

let lookup ~loc x env = 
  match Rfsm.Env.find x env with
  | Val_unknown -> raise (Uninitialized (Rfsm.Ident.to_string x,loc))
  | v -> v
  | exception Not_found ->
     raise (Rfsm.Misc.Fatal_error "Guest.Eval.lookup") (* Should not occur after TC *)

let rec eval_expr env e = match e.Annot.desc with
  | Syntax.EVar v -> lookup ~loc:e.Annot.loc v env
  | Syntax.EInt i -> Val_int (i,Value.int_kind_of_type e.Annot.typ) (* Constants are not truncated *)
  | Syntax.EBool i -> Val_bool i 
  | Syntax.EFloat f -> Val_float f 
  | Syntax.EChar c -> Val_char c 
  | Syntax.EBinop (op,e1,e2) -> 
     let f = Builtins.lookup op Builtins.eval_env in
     let v = 
       try f [eval_arg env e1; eval_arg env e2]
       with Stdlib.Division_by_zero -> raise (Division_by_zero e.Annot.loc) in
     int_result e v
  | Syntax.ECon0 c ->  Val_enum c.Rfsm.Ident.id
  | Syntax.EIndexed (a,idx) ->
     begin match lookup ~loc:e.Annot.loc a env with
     | Val_array vs ->
        let i = eval_expr_index a ~bounds:(0,Array.length vs-1) env idx in
        vs.(i)
     | Val_int (x,k) -> 
        let bounds = eval_bounds k in
        let i = eval_expr_index a ~bounds env idx in  
        Val_int (get_bits ~hi:i ~lo:i x, Unsigned 1)
     | _ -> Rfsm.Misc.fatal_error "Guest.Eval.eval_expr: EIndexed" (* Should not occur after TC *)
     end
  | Syntax.ERanged (a,idx1,idx2) ->
     begin
       match lookup ~loc:e.Annot.loc a env with
       | Val_int (x,k) ->
          let hi, lo = eval_bit_range ~loc:e.Annot.loc a k env idx1 idx2 in
          Val_int (get_bits ~hi ~lo x, Value.int_kind_of_type e.Annot.typ)
       | _ ->
          Rfsm.Misc.fatal_error "Guest.Eval.eval_expr: ERanged" (* Should not occur after TC *)
     end
  | Syntax.EArrExt es -> Val_array (Array.of_list (List.map (eval_expr env) es))
  | Syntax.ECond (e1, e2, e3) ->
     begin match eval_expr env e1 with
       | Val_bool true -> eval_expr env e2
       | Val_bool false -> eval_expr env e3
       | _ -> Rfsm.Misc.fatal_error "Guest.Eval.eval_expr.ECond"
     end
  | Syntax.ECast (e,te) ->
     let v = eval_expr env e in
     let t = Types.real_type te.Annot.typ in
     eval_cast ~loc:e.Annot.loc t v
   | Syntax.EFapp (f, es) ->
       begin 
         match List.assoc_opt f Builtins.eval_env with
         | Some prim -> (* Builtin unary operator (ex: [~-]) *)
            int_result e (prim (List.map (eval_arg env) es))
         | None -> 
         match lookup ~loc:e.Annot.loc f env with
         | Val_fn (args, body) -> 
            let env' = List.map2 (fun arg e -> Syntax.mk_ident arg, eval_expr env e) args es |> Env.init in
            let r = eval_expr env' body in
            int_result e r
         | _ -> raise (Illegal_application e)
       end
    | Syntax.ERecord (r,f) ->
       begin 
         match lookup ~loc:e.Annot.loc r env with
         | Val_record vs -> 
            begin
              try List.assoc f vs
              with Not_found -> Rfsm.Misc.fatal_error "Guest.Eval.eval_expr: ERrecord"
            end
         | v ->
            Rfsm.Misc.fatal_error "Guest.Eval.eval_expr: ERrecord"
       end
    | Syntax.ERecordExt fs ->
       Val_record (List.map (fun (n,e) -> n, eval_expr env e) fs)

and eval_arg env e = match eval_expr env e with
    | Val_unknown -> raise (Uninitialized (Rfsm.Ext.Format.to_string Syntax.pp_expr e, e.Annot.loc))
    | v -> v

and eval_expr_index a ~bounds:(lo,hi) env idx = 
  match eval_arg env idx with
  | Val_int (i,_) ->
     if i >= lo && i <= hi then i
     else raise (Out_of_bound (idx.Annot.loc, i, lo, hi))
  | _ -> raise (Rfsm.Misc.fatal_error "Guest.Eval.eval_array_index") (* Should not occur after TC *)

and eval_bounds k = 
  match k with 
  | Unsigned n | Signed n -> 0, n-1 
  | _ -> min_int, max_int

and eval_bit_range ~loc a k env idx1 idx2 = 
  let bounds = eval_bounds k in
  let hi = eval_expr_index a ~bounds env idx1 in
  let lo = eval_expr_index a ~bounds env idx2 in
  if lo > hi then raise (Invalid_bit_range (loc, hi, lo, snd bounds + 1));
  hi, lo

and eval_cast ~loc ty v =
  (* let mk v = Annot.{ desc=v; typ=Some ty; loc=loc } in *)
  let mk v = v in
  let to_int x = let k = Value.int_kind_of_type ty in Val_int (convert_int ~loc k x, k) in
  match v, ty with
  | Val_int (x,_), Types.TyConstr ("int", _, _) -> to_int x
  | Val_int (x,_), Types.TyConstr ("bool", _, _) -> mk (Val_bool (x <> 0))
  | Val_int (x,_), Types.TyConstr ("float", _, _) -> mk (Val_float (float_of_int x))
  (* | Val_int x, Types.TyConstr ("char", _, _) -> mk (Val_char (char_of_int x)) *)
  | Val_bool _, Types.TyConstr ("bool", _, _) -> v
  | Val_bool b, Types.TyConstr ("int", _, _) -> to_int (if b then 1 else 0)
  | Val_float _, Types.TyConstr ("float", _, _) -> v
  | Val_float x, Types.TyConstr ("int", _, _) -> to_int (int_of_float x)
  (* | Val_char x, Types.TyConstr ("int", _, _) -> mk (Val_int (int_of_char x)) *)
  | _, _ -> Rfsm.Misc.fatal_error "Eval.eval_cast" (* should not happen *)

let eval_bool env e = 
  match eval_expr env e with
  | Val_bool b -> b
  | _ -> raise (Illegal_expr e) (* Should not occur after TC *)

let upd_env lval v env = 
  (* The assigned value is first converted to the type of [lval] (see [conv_value]). Bound checking takes place here
     for arrays (ex: [a[i]:=v] with [i=10] and [a] of type [int array[10]]), ranged integers (ex: [r:=10] with [r]
     of type [int<0:9>]) and bit ranges (ex: [u[i:4]:=0] with [i=8] and [u] of type [uint<8>]) *)
  let v = conv_value lval v in
  let env' = match lval.Annot.desc with
  | Syntax.LvalVar x ->
     Env.upd x v env
  | Syntax.LvalIndex (x,idx) ->
     begin match lookup ~loc:lval.Annot.loc x env, v with
     | Val_array vs, _ ->
        let i = eval_expr_index x ~bounds:(0,Array.length vs-1) env idx in
        vs.(i) <- v;
        env (* In-place update ! *)
     | Val_int (dst,k), Val_int (v',_) ->
        let bounds = eval_bounds k in
        let i = eval_expr_index x ~bounds env idx in
        Env.upd x (Val_int (wrap k (set_bits ~hi:i ~lo:i ~dst v'), k)) env
     | _ -> Rfsm.Misc.fatal_error "Guest.Eval.upd_env"
     end
  | Syntax.LvalRange (x,idx1,idx2) ->
     begin
       match lookup ~loc:lval.Annot.loc x env, v with
       | Val_int (dst,k), Val_int (v',_) ->
          let hi, lo = eval_bit_range ~loc:lval.Annot.loc x k env idx1 idx2 in
          Env.upd x (Val_int (wrap k (set_bits ~hi ~lo ~dst v'), k)) env
       | _ -> Rfsm.Misc.fatal_error "Guest.Eval.upd_env"
     end
  | Syntax.LvalRField (r,f) ->
     begin match lookup ~loc:lval.Annot.loc r env with
     | Val_record fs ->
        Env.upd r (Val_record (Rfsm.Ext.List.replace_assoc f v fs)) env
     | _ -> Rfsm.Misc.fatal_error "Guest.Eval.upd_env"
     end
    in
    env'
