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

let () =
  Testo.interpret_argv ~project_name:"efuns" (fun _env ->
    List.flatten [
      Unit_text.tests ();
      Unit_frame.tests ();
      Unit_search.tests ();
      Unit_magit.tests ();
      Unit_make_mode.tests ();
    ]
  )
