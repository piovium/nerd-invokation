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

type detail_log_type = Phase | Skill | Event | Primitive | Mutation | Other
[@@deriving show, eq]

type resolution_mode = Normal | Precalculate | Preview [@@deriving show, eq]

let resolution_mode_to_string = function
  | Normal -> "normal"
  | Precalculate -> "precalculate"
  | Preview -> "preview"

type entry = {
  log_type : detail_log_type;
  env : resolution_mode;
  value : string;
  mutable children : entry list;
}

type t = {
  mutable environment : resolution_mode;
  mutable root : entry list;
  mutable stack : entry list;
}

let create () : t = { environment = Normal; root = []; stack = [] }

let log logger log_type value =
  let e = { log_type; env = logger.environment; value; children = [] } in
  match logger.stack with
  | [] -> logger.root <- logger.root @ [ e ]
  | parent :: _ -> parent.children <- parent.children @ [ e ]

let with_sub_log logger log_type value f =
  let e = { log_type; env = logger.environment; value; children = [] } in
  (match logger.stack with
  | [] -> logger.root <- logger.root @ [ e ]
  | parent :: _ -> parent.children <- parent.children @ [ e ]);
  logger.stack <- e :: logger.stack;
  Fun.protect
    ~finally:(fun () ->
      match logger.stack with _ :: rest -> logger.stack <- rest | [] -> ())
    f

let get_logs logger = logger.root

let clear_logs logger =
  logger.root <- [];
  logger.stack <- []

let format_stack (entries : entry list) : string =
  let rec collect acc = function
    | [] -> acc
    | es ->
        let last = List.hd (List.rev es) in
        let env_str =
          match last.env with
          | Normal -> ""
          | m -> Printf.sprintf "[%s]" (resolution_mode_to_string m)
        in
        let line = Printf.sprintf "    when %s %s" last.value env_str in
        collect (line :: acc) last.children
  in
  collect [] entries |> String.concat "\n"
