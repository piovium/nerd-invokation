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
module Proto = Nerd_typings.Proto

type _ Effect.t +=
  | Rpc : {
      who : Player_id.t;
      request : Proto.Rpc.Request.t;
    }
      -> Proto.Rpc.Response.t Effect.t
  | Notify : {
      who : Player_id.t;
      notification : Proto.Notification.Notification.t;
    }
      -> unit Effect.t
  | Pause : {
      state : Core_types.game_state;
      mutations : Core_types.mutation list;
      can_resume : bool;
    }
      -> unit Effect.t

let perform_rpc ~who ~request = Effect.perform (Rpc { who; request })

let perform_notify ~who ~notification =
  Effect.perform (Notify { who; notification })

let perform_pause ~state ~mutations ~can_resume =
  Effect.perform (Pause { state; mutations; can_resume })
