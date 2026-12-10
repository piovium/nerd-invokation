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

module Proto = struct
  module Enums = Enums
  module Action = Action
  module State = State
  module Mutation = Mutation
  module Preview = Preview
  module Rpc = Rpc
  module Notification = Notification
end

module Common_enums = Common_enums
module Dice_requirement = Dice_requirement
module Deck = Deck

let encode_to_bytes (to_proto : 'a -> Ocaml_protoc_plugin.Writer.t) (v : 'a) :
    bytes =
  Ocaml_protoc_plugin.Writer.contents (to_proto v) |> Bytes.of_string

let encode_to_string (to_proto : 'a -> Ocaml_protoc_plugin.Writer.t) (v : 'a) :
    string =
  Ocaml_protoc_plugin.Writer.contents (to_proto v)

let decode_from_string
    (from_proto :
      Ocaml_protoc_plugin.Reader.t ->
      ('a, [> Ocaml_protoc_plugin.Result.error ]) result) (s : string) :
    ('a, string) result =
  match from_proto (Ocaml_protoc_plugin.Reader.create s) with
  | Ok v -> Ok v
  | Error e -> Error (Ocaml_protoc_plugin.Result.show_error e)

let decode_from_bytes from_proto (b : bytes) =
  decode_from_string from_proto (Bytes.to_string b)
