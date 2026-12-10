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

type t =
  | V3_3_0
  | V3_4_0
  | V3_5_0
  | V3_6_0
  | V3_7_0
  | V3_8_0
  | V4_0_0
  | V4_1_0
  | V4_2_0
  | V4_3_0
  | V4_4_0
  | V4_5_0
  | V4_6_0
  | V4_6_1
  | V4_7_0
  | V4_8_0
  | V5_0_0
  | V5_1_0
  | V5_2_0
  | V5_3_0
  | V5_4_0
  | V5_5_0
  | V5_6_0
  | V5_7_0
  | V5_8_0
  | V6_0_0
  | V6_1_0
  | V6_2_0
  | V6_3_0
  | V6_4_0
  | V6_5_0
  | V6_6_0
  | V6_7_0
  | V7_0_0
  | V7_1_0
  | V7_2_0
[@@deriving show, eq]

let versions : t list =
  [
    V3_3_0;
    V3_4_0;
    V3_5_0;
    V3_6_0;
    V3_7_0;
    V3_8_0;
    V4_0_0;
    V4_1_0;
    V4_2_0;
    V4_3_0;
    V4_4_0;
    V4_5_0;
    V4_6_0;
    V4_6_1;
    V4_7_0;
    V4_8_0;
    V5_0_0;
    V5_1_0;
    V5_2_0;
    V5_3_0;
    V5_4_0;
    V5_5_0;
    V5_6_0;
    V5_7_0;
    V5_8_0;
    V6_0_0;
    V6_1_0;
    V6_2_0;
    V6_3_0;
    V6_4_0;
    V6_5_0;
    V6_6_0;
    V6_7_0;
    V7_0_0;
    V7_1_0;
    V7_2_0;
  ]

let to_string = function
  | V3_3_0 -> "v3.3.0"
  | V3_4_0 -> "v3.4.0"
  | V3_5_0 -> "v3.5.0"
  | V3_6_0 -> "v3.6.0"
  | V3_7_0 -> "v3.7.0"
  | V3_8_0 -> "v3.8.0"
  | V4_0_0 -> "v4.0.0"
  | V4_1_0 -> "v4.1.0"
  | V4_2_0 -> "v4.2.0"
  | V4_3_0 -> "v4.3.0"
  | V4_4_0 -> "v4.4.0"
  | V4_5_0 -> "v4.5.0"
  | V4_6_0 -> "v4.6.0"
  | V4_6_1 -> "v4.6.1"
  | V4_7_0 -> "v4.7.0"
  | V4_8_0 -> "v4.8.0"
  | V5_0_0 -> "v5.0.0"
  | V5_1_0 -> "v5.1.0"
  | V5_2_0 -> "v5.2.0"
  | V5_3_0 -> "v5.3.0"
  | V5_4_0 -> "v5.4.0"
  | V5_5_0 -> "v5.5.0"
  | V5_6_0 -> "v5.6.0"
  | V5_7_0 -> "v5.7.0"
  | V5_8_0 -> "v5.8.0"
  | V6_0_0 -> "v6.0.0"
  | V6_1_0 -> "v6.1.0"
  | V6_2_0 -> "v6.2.0"
  | V6_3_0 -> "v6.3.0"
  | V6_4_0 -> "v6.4.0"
  | V6_5_0 -> "v6.5.0"
  | V6_6_0 -> "v6.6.0"
  | V6_7_0 -> "v6.7.0"
  | V7_0_0 -> "v7.0.0"
  | V7_1_0 -> "v7.1.0"
  | V7_2_0 -> "v7.2.0"

let of_string s = List.find_opt (fun v -> String.equal (to_string v) s) versions
let init_version = V3_3_0
let current_version = V7_2_0

let index v =
  let rec find i = function
    | [] -> invalid_arg "Version.index"
    | x :: xs -> if equal x v then i else find (i + 1) xs
  in
  find 0 versions

let compare a b = Int.compare (index a) (index b)
let lt a b = index a < index b
let ge a b = index a >= index b

type official_predicate = Since | Until [@@deriving show, eq]

type official_version_data = { predicate : official_predicate; version : t }
[@@deriving show, eq]

type version_info = Official of official_version_data [@@deriving show, eq]

let default_version_info =
  Official { predicate = Since; version = init_version }

let resolve_official_version (get_info : 'a -> version_info)
    (candidates : 'a list) (required_version : t) : 'a option =
  let since =
    List.find_opt
      (fun c ->
        match get_info c with
        | Official { predicate = Since; _ } -> true
        | Official { predicate = Until; _ } -> false)
      candidates
  in
  let until =
    candidates
    |> List.filter_map (fun c ->
        match get_info c with
        | Official { predicate = Until; version }
          when compare version required_version >= 0 ->
            Some (c, version)
        | _ -> None)
    |> List.stable_sort (fun (_, v1) (_, v2) -> compare v1 v2)
    |> List.map fst
  in
  match since with
  | None -> None
  | Some s -> (
      let (Official { version = since_ver; _ }) = get_info s in
      if compare since_ver required_version > 0 then None
      else match until with [] -> Some s | u :: _ -> Some u)

type dependency_info = { id : int; dependencies : int list }

module IntMap = CCMap.Make (Int)
module IntSet = CCSet.Make (Int)

type official_version_map = { base : t; overrides : t IntMap.t }
type 'a version_resolver = (int * version_info) list -> int option

let build_official_version_map ?(base_version = current_version)
    ?(versions = []) ?(dependencies = []) () : official_version_map =
  let explicit =
    List.fold_left
      (fun acc (id, v) -> IntMap.add id v acc)
      IntMap.empty versions
  in
  let dep_map =
    List.fold_left
      (fun acc d -> IntMap.add d.id d.dependencies acc)
      IntMap.empty dependencies
  in
  let propagated = ref IntMap.empty in
  let rec propagate id version ~is_root visiting path =
    if (not is_root) && IntMap.mem id explicit then ()
    else
      let should_continue =
        if not is_root then (
          match IntMap.find_opt id !propagated with
          | Some (prev_ver, prev_path) ->
              if not (equal prev_ver version) then
                let fmt_path p =
                  String.concat " -> " (List.map string_of_int p)
                in
                failwith
                  (Printf.sprintf
                     "Entity %d has conflicting propagated versions: %s vs %s\n\
                      Propagation paths:\n\
                     \  %s: %s\n\
                     \  %s: %s"
                     id (to_string prev_ver) (to_string version)
                     (to_string prev_ver) (fmt_path prev_path)
                     (to_string version) (fmt_path path))
              else false
          | None ->
              propagated := IntMap.add id (version, path) !propagated;
              true)
        else true
      in
      if should_continue && not (IntSet.mem id visiting) then
        let visiting' = IntSet.add id visiting in
        let deps = Option.value ~default:[] (IntMap.find_opt id dep_map) in
        List.iter
          (fun dep_id ->
            propagate dep_id version ~is_root:false visiting' (path @ [ dep_id ]))
          deps
  in
  List.iter
    (fun (root_id, version) ->
      propagate root_id version ~is_root:true IntSet.empty [ root_id ])
    versions;
  let merged =
    IntMap.fold (fun id (v, _) acc -> IntMap.add id v acc) !propagated explicit
  in
  { base = base_version; overrides = merged }

let resolve_with_map (vmap : official_version_map) (get_id : 'a -> int)
    (get_info : 'a -> version_info) (candidates : 'a list) : 'a option =
  match candidates with
  | [] -> None
  | c0 :: _ ->
      let id = get_id c0 in
      let req_ver =
        Option.value ~default:vmap.base (IntMap.find_opt id vmap.overrides)
      in
      resolve_official_version get_info candidates req_ver
