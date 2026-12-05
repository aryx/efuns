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

(* Unit tests for Make_mode, the Makefile mode using semgrep-pfff-langs *)

let content = "CC = cc\nall: prog\n\t$(CC) -o prog prog.c\n"

(* a buffer for a file, whose major mode is set from the file's name *)
let buffer_of_file filename =
  Testutil_efuns.init_editor ();
  let text = Text.create content in
  Ebuffer.create (Filename.basename filename) (Some filename) text
    (Keymap.create ())

(* Make_mode must win over the regexp-based Makefile_mode of prog_modes/,
 * which also matches Makefiles *)
let test_mode_of_file () =
  [ "/src/Makefile"; "/src/Makefile.config"; "/src/GNUmakefile";
    "/src/mkfile"; "/src/Buildfile"; "/src/rules.mk" ]
  |> List.iter (fun filename ->
    let (buf : Efuns.buffer) = buffer_of_file filename in
    Alcotest.(check string) filename
      Make_mode.mode.maj_name buf.buf_major_mode.maj_name);
  (* not the old mode's, but still in the binary *)
  Alcotest.(check bool) "old mode is another one" true
    (Make_mode.mode.maj_name <> Makefile_mode.mode.maj_name)

let test_colored () =
  let (buf : Efuns.buffer) = buffer_of_file "/src/Makefile" in
  let text = buf.buf_text in
  let attr_at pos =
    Text.with_new_point text (fun point ->
      Text.set_position text point pos;
      Text.get_attr text point)
  in
  (* the variable CC being defined, the target all, a recipe word *)
  [ 0, "CC"; 8, "all"; 23, "-o" ] |> List.iter (fun (pos, what) ->
    Alcotest.(check bool) (what ^ " is colored") true
      (attr_at pos <> Text.direct_attr));
  (* recipes need literal tabs *)
  Alcotest.(check bool) "tab minor mode" true
    (List.memq Tab_mode.mode buf.buf_minor_modes)

let tests () =
  Testo.categorize "make_mode" [
    Testo.create "mode of a Makefile, mkfile, Buildfile" test_mode_of_file;
    Testo.create "Makefile colored" test_colored;
  ]
