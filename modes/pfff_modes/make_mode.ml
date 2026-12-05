(* Claude Code
 *
 * Copyright (C) 2026 Yoann Padioleau
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file license.txt.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * license.txt for more details.
 *)
open Efuns

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Makefile major mode using the parser and highlighter in
 * semgrep-pfff-langs (languages-build/makefile/), for GNU make's Makefile,
 * Plan 9 mk's mkfile, and tiny-build's Buildfile.
 *
 * This allows both efuns and codemap to share the same Makefile
 * highlighting logic. It replaces the regexp-based Makefile_mode in
 * prog_modes/ for those files: its hook runs after Makefile_mode's, so
 * its entries come first in modes_alist.
 *)

(*****************************************************************************)
(* Colors *)
(*****************************************************************************)

let color_buffer buf =
  let s = Text.to_string buf.buf_text in
  UTmp.with_temp_file ~contents:s ~suffix:"mk" (fun file ->
    Pfff_modes.colorize_and_set_outlines Parse_and_highlight.makefile buf file
  )

(*****************************************************************************)
(* The mode *)
(*****************************************************************************)
let hooks = Store.create_abstr "make_mode_hook"

let mode = Ebuffer.new_major_mode "Makefile(Semgrep)" (Some (fun buf ->
  color_buffer buf;

  Minor_modes.enable_minor_on_buf Paren_mode.mode buf;
  (* a recipe starts with a tab in GNU make *)
  Minor_modes.enable_minor_on_buf Tab_mode.mode buf;

  let hooks = Var.get_var buf hooks in
  Hooks.exec_hooks hooks buf;
))

let make_mode =
  Major_modes.enable_major_mode mode
[@@interactive]

(*****************************************************************************)
(* Setup *)
(*****************************************************************************)

let _ =
  Hooks.add_start_hook (fun () ->
    Var.add_global Ebuffer.modes_alist [
      (* also Makefile.config, Makefile.in ... *)
      ".*/[Mm]akefile.*", mode;
      ".*/GNUmakefile$", mode;
      ".*/mkfile$", mode;
      ".*/Buildfile$", mode;
      ".*\\.mk$", mode;
    ];

    (* recolor at save time *)
    Var.set_major_var mode Ebuffer.saved_buffer_hooks
      (color_buffer::(Var.get_global Ebuffer.saved_buffer_hooks));
    Var.set_global hooks [];
  )
