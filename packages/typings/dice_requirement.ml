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

open Common_enums
module ReqMap = CCMap.Make (Dice_req_type)

type t = int ReqMap.t

let equal = ReqMap.equal Int.equal

let pp fmt m =
  Format.fprintf fmt "{%s}"
    (ReqMap.to_list m
    |> List.map (fun (k, v) -> Printf.sprintf "%s:%d" (Dice_req_type.show k) v)
    |> String.concat ", ")

let show m = Format.asprintf "%a" pp m
let empty : t = ReqMap.singleton Dice_req_type.Aligned 0

let normalize (m : t) : t =
  let cleaned = ReqMap.filter (fun _ v -> v <> 0) m in
  if ReqMap.is_empty cleaned then empty else cleaned

let of_list (pairs : (Dice_req_type.t * int) list) : t =
  let m =
    List.fold_left
      (fun acc (k, v) ->
        ReqMap.update k
          (function None -> Some v | Some prev -> Some (prev + v))
          acc)
      ReqMap.empty pairs
  in
  normalize m

let of_list_raw (pairs : (Dice_req_type.t * int) list) : t =
  List.fold_left (fun acc (k, v) -> ReqMap.add k v acc) ReqMap.empty pairs

let to_list (m : t) : (Dice_req_type.t * int) list = ReqMap.to_list m
let get (k : Dice_req_type.t) (m : t) : int option = ReqMap.find_opt k m

let get_or_zero (k : Dice_req_type.t) (m : t) : int =
  Option.value ~default:0 (ReqMap.find_opt k m)

let mem (k : Dice_req_type.t) (m : t) : bool = ReqMap.mem k m
let set (k : Dice_req_type.t) (v : int) (m : t) : t = ReqMap.add k v m
let cost_size (m : t) : int = ReqMap.fold (fun _ v acc -> acc + v) m 0

let dice_cost_size (m : t) : int =
  ReqMap.fold
    (fun k v acc -> match k with Energy | Legend -> acc | _ -> acc + v)
    m 0

let deduct_cost (m : t) (available_types : Dice_req_type.t list) (count : int) :
    t =
  let rec loop rem acc = function
    | [] -> acc
    | _ when rem <= 0 -> acc
    | ty :: rest ->
        let cur = get_or_zero ty acc in
        let next = ReqMap.add ty (max 0 (cur - rem)) acc in
        loop (rem - cur) next rest
  in
  loop count m available_types

let append_cost (m : t) (available_types : Dice_req_type.t list) (count : int) :
    t =
  let rec find_first = function
    | [] -> ReqMap.add Dice_req_type.Aligned count m
    | ty :: rest -> (
        match ReqMap.find_opt ty m with
        | Some cur -> ReqMap.add ty (cur + count) m
        | None -> find_first rest)
  in
  find_first available_types

let to_proto (m : t) : Enums.DiceRequirement.t list =
  ReqMap.to_list m
  |> List.map (fun (k, count) ->
      Enums.DiceRequirement.make ~type':(Dice_req_type.to_proto k) ~count ())

let of_proto (reqs : Enums.DiceRequirement.t list) : t =
  List.map
    (fun (r : Enums.DiceRequirement.t) ->
      (Dice_req_type.of_proto r.type', r.count))
    reqs
  |> of_list
