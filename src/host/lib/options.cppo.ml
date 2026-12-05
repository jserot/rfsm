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

(** Compiler options *)

type target = Dot | Sim | CTask | SystemC | Vhdl 
let main_prefix = ref "main"
let target = ref None
let use_old_syntax = ref false
let target_dir = ref "."
let main_name = ref ""
let print_version = ref false
let do_run = ref false
let dump_tenv = ref false
let dump_typed = ref false
let dump_static = ref false
let dot_abbrev_types = ref false
let normalize = ref false
let dump_backtrace = ref false
(* let gui = ref false *)
let server_mode = ref false
let verbose = ref false
let socket_port = ref 12345

let set_main_prefix p = main_prefix := p
let set_old_syntax () = use_old_syntax := true
let set_sim () = target := Some Sim
let set_dot () = target := Some Dot
let set_ctask () = target := Some CTask
let set_systemc () = target := Some SystemC
let set_vhdl () = target := Some Vhdl
let set_print_version () = print_version := true
let set_dump_typed () = dump_typed := true
let set_dump_tenv () = dump_tenv := true
let set_dump_static () = dump_static := true
let set_target_dir name = target_dir := name
let set_main_name name = main_name := name
let set_normalize () = normalize := true
(* let set_gui () = gui := true *)
let set_server_mode () = server_mode := true
let set_verbose () = verbose := true
let set_socket_port path = socket_port := path

let set_synchronous_actions () =
  Dynamic.cfg.act_semantics <- Misc.Synchronous;
  Systemc.cfg.sc_act_semantics <- Misc.Synchronous;
  Vhdl.cfg.vhdl_act_semantics <- Misc.Synchronous
let set_sequential_actions () =
  Dynamic.cfg.act_semantics <- Misc.Sequential;
  Systemc.cfg.sc_act_semantics <- Misc.Sequential;
  Vhdl.cfg.vhdl_act_semantics <- Misc.Sequential
let set_sim_trace level = Dynamic.cfg.verbose_level <- level

let set_dot_captions () = Dot.cfg.show_captions <- true
let set_dot_short_trans () =  Dot.cfg.Dot.trans_vlayout <- false
let set_show_models () =
  Dot.cfg.show_models <- true;
  Ctask.cfg.show_models <- true;
  Systemc.cfg.show_models <- true
let set_dot_abbrev_types () =  Dot.cfg.Dot.abbrev_types <- true
let set_dot_qual_ids () = Dot.cfg.Dot.qual_ids <- true
let set_dot_boxed () = Dot.cfg.Dot.boxed <- true

let set_vcd_default_int_size s = Vcd.cfg.Vcd.default_int_size <- s

let set_lib_dir d =
  Systemc.cfg.Systemc.sc_lib_dir <- d;
  Vhdl.cfg.Vhdl.vhdl_lib_dir <- d

let set_stop_time d =
  Systemc.cfg.Systemc.sc_stop_time <- d;
  Vhdl.cfg.Vhdl.vhdl_stop_time <- d

let set_systemc_time_unit u = Systemc.cfg.Systemc.sc_time_unit <- u
let set_sc_trace () = Systemc.cfg.Systemc.sc_trace <- true
let set_sc_double_float () = Systemc.cfg.Systemc.sc_double_float <- true

let set_vhdl_time_unit u = Vhdl.cfg.Vhdl.vhdl_time_unit <- u
let set_vhdl_ev_duration d = Vhdl.cfg.Vhdl.vhdl_ev_duration <- d
let set_vhdl_rst_duration d = Vhdl.cfg.Vhdl.vhdl_reset_duration <- d
let set_vhdl_use_numeric_std () = Vhdl_types.cfg.vhdl_use_numeric_std <- true
let set_vhdl_bool_as_bool () = Vhdl_types.cfg.vhdl_bool_as_bool <- true
let set_vhdl_trace () = Vhdl.cfg.Vhdl.vhdl_trace <- true
let set_vhdl_dump_ghw () = Vhdl.cfg.Vhdl.vhdl_dump_format <- Vhdl.Ghw

(** Saving and restoring the settings *)

(* [save_settings ()] returns a function restoring all the settings which can be changed by the options above to their
   values at the time of the call. In server mode, the settings are restored before each compilation : otherwise, the
   options given for a compilation would remain set for all the following ones.
   NOTE : any setting changed by a new option must be added here *)
let save_settings () =
  let main_prefix0 = !main_prefix and target0 = !target and use_old_syntax0 = !use_old_syntax
  and target_dir0 = !target_dir and main_name0 = !main_name and print_version0 = !print_version
  and do_run0 = !do_run and dump_tenv0 = !dump_tenv and dump_typed0 = !dump_typed and dump_static0 = !dump_static
  and dot_abbrev_types0 = !dot_abbrev_types and normalize0 = !normalize and dump_backtrace0 = !dump_backtrace
  and server_mode0 = !server_mode and verbose0 = !verbose and socket_port0 = !socket_port in
  let dyn = Dynamic.cfg.act_semantics, Dynamic.cfg.verbose_level in
  let dot = Dot.cfg.show_captions, Dot.cfg.trans_vlayout, Dot.cfg.show_models, Dot.cfg.abbrev_types,
            Dot.cfg.qual_ids, Dot.cfg.boxed in
  let ctask = Ctask.cfg.show_models in
  let sc = Systemc.cfg.sc_act_semantics, Systemc.cfg.sc_lib_dir, Systemc.cfg.sc_stop_time, Systemc.cfg.sc_time_unit,
           Systemc.cfg.sc_trace, Systemc.cfg.sc_double_float, Systemc.cfg.show_models in
  let vhdl = Vhdl.cfg.vhdl_act_semantics, Vhdl.cfg.vhdl_lib_dir, Vhdl.cfg.vhdl_stop_time, Vhdl.cfg.vhdl_time_unit,
             Vhdl.cfg.vhdl_ev_duration, Vhdl.cfg.vhdl_reset_duration, Vhdl.cfg.vhdl_trace, Vhdl.cfg.vhdl_dump_format in
  let vhdl_types = Vhdl_types.cfg.vhdl_use_numeric_std, Vhdl_types.cfg.vhdl_bool_as_bool in
  let vcd = Vcd.cfg.default_int_size in
  fun () ->
    main_prefix := main_prefix0; target := target0; use_old_syntax := use_old_syntax0;
    target_dir := target_dir0; main_name := main_name0; print_version := print_version0;
    do_run := do_run0; dump_tenv := dump_tenv0; dump_typed := dump_typed0; dump_static := dump_static0;
    dot_abbrev_types := dot_abbrev_types0; normalize := normalize0; dump_backtrace := dump_backtrace0;
    server_mode := server_mode0; verbose := verbose0; socket_port := socket_port0;
    let (a, l) = dyn in
    Dynamic.cfg.act_semantics <- a; Dynamic.cfg.verbose_level <- l;
    let (c, t, m, ab, q, b) = dot in
    Dot.cfg.show_captions <- c; Dot.cfg.trans_vlayout <- t; Dot.cfg.show_models <- m; Dot.cfg.abbrev_types <- ab;
    Dot.cfg.qual_ids <- q; Dot.cfg.boxed <- b;
    Ctask.cfg.show_models <- ctask;
    let (a, d, st, u, tr, df, m) = sc in
    Systemc.cfg.sc_act_semantics <- a; Systemc.cfg.sc_lib_dir <- d; Systemc.cfg.sc_stop_time <- st;
    Systemc.cfg.sc_time_unit <- u; Systemc.cfg.sc_trace <- tr; Systemc.cfg.sc_double_float <- df;
    Systemc.cfg.show_models <- m;
    let (a, d, st, u, ev, rst, tr, df) = vhdl in
    Vhdl.cfg.vhdl_act_semantics <- a; Vhdl.cfg.vhdl_lib_dir <- d; Vhdl.cfg.vhdl_stop_time <- st;
    Vhdl.cfg.vhdl_time_unit <- u; Vhdl.cfg.vhdl_ev_duration <- ev; Vhdl.cfg.vhdl_reset_duration <- rst;
    Vhdl.cfg.vhdl_trace <- tr; Vhdl.cfg.vhdl_dump_format <- df;
    let (n, b) = vhdl_types in
    Vhdl_types.cfg.vhdl_use_numeric_std <- n; Vhdl_types.cfg.vhdl_bool_as_bool <- b;
    Vcd.cfg.default_int_size <- vcd
