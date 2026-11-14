(* SPDX-License-Identifier: LGPL-2.1-or-later *)
(*
 * OCanren.
 * Copyright (C) 2015-2025
 * Dmitri Boulytchev, Dmitry Kosarev, Alexey Syomin, Evgeny Moiseenko
 * St.Petersburg State University, JetBrains Research
 *
 * This software is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License version 2, as published by the Free Software Foundation.
 *
 * This software is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
 *
 * See the GNU Library General Public License version 2 for more details
 * (enclosed in the file COPYING).
 *)

(** {1 Relational strings} *)

open Logic
open Core

(** {2 GT-related API} *)

(** Synonym for string type *)
@type t = GT.string with show, html, eq, compare, foldr, foldl, gmap, fmt

(** Ground string (the regular one) *)
@type ground = GT.string with show, html, eq, compare, foldr, foldl, gmap, fmt

(** Logic string *)
@type logic = GT.string Logic.logic with show, html, eq, compare, foldr, foldl, gmap, fmt

(** Type synonyms to comply with the generic naming scheme *)
@type string       = ground with show, html, eq, compare, foldr, foldl, gmap, fmt
@type string_logic = logic  with show, html, eq, compare, foldr, foldl, gmap, fmt

(** {2 Relational API} *)

(** Logic injection (for reification) *)
val inj : ground -> logic

(** A synonym for injected string; use [Logic.inji] operator to make a [groundi] from a regular [string] *)
type groundi = ground ilogic

(** Reifier *)
val reify: (string ilogic, string Logic.logic) Reifier.t

(** Shallow reifier *)
val prj_exn: (string ilogic, string) Reifier.t

(** Synonyms to comply with the generic naming scheme *)
val reify_string   : (string ilogic, string Logic.logic) Reifier.t
val prj_exn_string : (string ilogic, string) Reifier.t
