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
module Dice_req = Nerd_typings.Dice_requirement
module DiceSet = CCSet.Make (Dice_type)

let dice_index (d : Dice_type.t) : int =
  match d with Dice_type.Anemo -> 9 | _ -> Dice_type.to_int d

type dice_bucket = { dtype : Dice_type.t; mutable count : int }

let repeat n x = List.init (max 0 n) (fun _ -> x)
let bool_float b = if b then 1. else 0.

let compare_float_lists (a : float list) (b : float list) : int =
  let rec loop xs ys =
    match (xs, ys) with
    | x :: xt, y :: yt ->
        let x_nan = Float.is_nan x in
        let y_nan = Float.is_nan y in
        if x_nan <> y_nan then if x_nan then 1 else -1
        else if x < y then -1
        else if x > y then 1
        else loop xt yt
    | [], [] -> 0
    | [], _ -> -1
    | _, [] -> 1
  in
  loop a b

let stable_sort_by arr proj =
  List.map (fun el -> (el, proj el)) arr
  |> List.stable_sort (fun (_, pa) (_, pb) -> compare_float_lists pa pb)
  |> List.map fst

let choose_dice_value ~(required : Dice_req.t) ~(dice : Dice_type.t list)
    ~(useful_dice : DiceSet.t) ~(target_dice : DiceSet.t)
    ~(disallow_dice : DiceSet.t) : Dice_type.t list =
  let omni_count =
    ref
      (if DiceSet.mem Dice_type.Omni disallow_dice then 0
       else List.length (List.filter (Dice_type.equal Dice_type.Omni) dice))
  in
  let buckets : dice_bucket list =
    List.fold_left
      (fun acc d ->
        if DiceSet.mem d disallow_dice || Dice_type.equal d Dice_type.Omni then
          acc
        else
          match List.find_opt (fun b -> Dice_type.equal b.dtype d) acc with
          | Some b ->
              b.count <- b.count + 1;
              acc
          | None -> acc @ [ { dtype = d; count = 1 } ])
      [] dice
  in
  let result = ref [] in
  let specific_reqs =
    Dice_req.to_list required
    |> List.filter_map (fun (k, cnt) ->
        match k with
        | Dice_req_type.Cryo | Hydro | Pyro | Electro | Anemo | Geo | Dendro ->
            Dice_req_type.to_dice_type k |> Option.map (fun dt -> (dt, cnt))
        | Void | Aligned | Energy | Legend -> None)
  in
  let pay_specific () =
    List.for_all
      (fun (req_dt, req_cnt) ->
        match
          List.find_opt (fun b -> Dice_type.equal b.dtype req_dt) buckets
        with
        | Some target when target.count + !omni_count >= req_cnt ->
            let target_cnt = min target.count req_cnt in
            let omni_used = req_cnt - target_cnt in
            result :=
              !result
              @ repeat target_cnt target.dtype
              @ repeat omni_used Dice_type.Omni;
            target.count <- target.count - target_cnt;
            omni_count := !omni_count - omni_used;
            true
        | _ when !omni_count >= req_cnt ->
            result := !result @ repeat req_cnt Dice_type.Omni;
            omni_count := !omni_count - req_cnt;
            true
        | _ -> false)
      specific_reqs
  in
  let pay_aligned () =
    match Dice_req.get Dice_req_type.Aligned required with
    | None -> true
    | Some req_cnt -> (
        let sorted =
          stable_sort_by buckets (fun b ->
              [
                bool_float (DiceSet.mem b.dtype useful_dice);
                (if b.count >= req_cnt then -1. else 0.);
                bool_float (DiceSet.mem b.dtype target_dice);
                float_of_int (abs (b.count - req_cnt));
                float_of_int (dice_index b.dtype);
              ])
        in
        let min_same_count = max 0 (req_cnt - !omni_count) in
        match List.find_opt (fun b -> b.count >= min_same_count) sorted with
        | Some target ->
            let target_cnt = min target.count req_cnt in
            let omni_used = req_cnt - target_cnt in
            result :=
              !result
              @ repeat target_cnt target.dtype
              @ repeat omni_used Dice_type.Omni;
            target.count <- target.count - target_cnt;
            omni_count := !omni_count - omni_used;
            true
        | None when !omni_count >= req_cnt ->
            result := !result @ repeat req_cnt Dice_type.Omni;
            omni_count := !omni_count - req_cnt;
            true
        | None -> false)
  in
  let pay_void () =
    match Dice_req.get Dice_req_type.Void required with
    | None -> true
    | Some req_cnt ->
        let sorted =
          stable_sort_by buckets (fun b ->
              [
                bool_float (DiceSet.mem b.dtype useful_dice);
                bool_float (DiceSet.mem b.dtype target_dice);
                float_of_int b.count;
                float_of_int (dice_index b.dtype);
              ])
        in
        let flat =
          List.concat_map (fun b -> repeat b.count b.dtype) sorted
          @ repeat !omni_count Dice_type.Omni
        in
        if List.length flat >= req_cnt then (
          result := !result @ CCList.take req_cnt flat;
          true)
        else false
  in
  if pay_specific () && pay_aligned () && pay_void () then !result else []

let remove_first_matching pred lst =
  let rec loop acc = function
    | [] -> None
    | x :: xs ->
        if pred x then Some (List.rev_append acc xs) else loop (x :: acc) xs
  in
  loop [] lst

let check_dice ~(required : Dice_req.t) (chosen : Dice_type.t list) : bool =
  match Dice_req.get Dice_req_type.Aligned required with
  | Some req_cnt ->
      if req_cnt <> List.length chosen then false
      else
        let unique = DiceSet.of_list chosen in
        let size = DiceSet.cardinal unique in
        (size = 0 && req_cnt = 0)
        || size = 1
        || (size = 2 && DiceSet.mem Dice_type.Omni unique)
  | None ->
      let void_count = ref 0 in
      let specific = ref [] in
      List.iter
        (fun (k, count) ->
          match k with
          | Dice_req_type.Energy | Legend | Aligned -> ()
          | Void -> void_count := !void_count + count
          | Cryo | Hydro | Pyro | Electro | Anemo | Geo | Dendro -> (
              match Dice_req_type.to_dice_type k with
              | Some dt -> specific := !specific @ repeat count dt
              | None -> ()))
        (Dice_req.to_list required);
      let rec check rem = function
        | [] -> List.length rem = !void_count
        | r :: rest -> (
            match remove_first_matching (Dice_type.equal r) rem with
            | Some rem' -> check rem' rest
            | None -> (
                match
                  remove_first_matching (Dice_type.equal Dice_type.Omni) rem
                with
                | Some rem' -> check rem' rest
                | None -> false))
      in
      check chosen !specific
