(* Copyright (C) 2026 Piovium Labs
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Affero General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program.  If not, see <https://www.gnu.org/licenses/>. *)

open Nerd_typings.Common_enums

exception Core_internal_error of string
exception Core_conflict_error of string
exception Entity_not_found_error of int
exception Data_error of string
exception Io_error of Player_id.t * string
exception Preview_aborted of string
exception Io_not_provided

let () =
  Printexc.register_printer (function
    | Core_internal_error msg -> Some ("Core_internal_error: " ^ msg)
    | Core_conflict_error msg -> Some ("Core_conflict_error: " ^ msg)
    | Entity_not_found_error id ->
        Some
          (Printf.sprintf "Entity_not_found_error: Cannot found entity %d" id)
    | Data_error msg -> Some ("Data_error: " ^ msg)
    | Io_error (who, msg) ->
        Some
          (Printf.sprintf "Io_error(player %d): %s" (Player_id.to_int who) msg)
    | Preview_aborted msg -> Some ("Preview_aborted: " ^ msg)
    | Io_not_provided -> Some "Io_not_provided"
    | _ -> None)
