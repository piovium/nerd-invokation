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

module Dice = Dice

let flip = Nerd_typings.Common_enums.Player_id.flip
let pair x = (x, x)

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

let to_sorted_by (arr : 'a list) (proj : 'a -> float list) : 'a list =
  List.map (fun el -> (el, proj el)) arr
  |> List.stable_sort (fun (_, pa) (_, pb) -> compare_float_lists pa pb)
  |> List.map fst

let to_sorted_by_scalar (arr : 'a list) (proj : 'a -> float) : 'a list =
  to_sorted_by arr (fun x -> [ proj x ])
