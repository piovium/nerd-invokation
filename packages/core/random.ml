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

let a = 48271L
let m = 2147483647L
let () = Stdlib.Random.self_init ()

(** Random integer in 0..2147483646, safe on both 32-bit and 64-bit targets. *)
let random_seed () : int =
  let hi = Int64.of_int (Stdlib.Random.bits ()) in
  let lo = Int64.of_int (Stdlib.Random.bits () land 1) in
  let raw = Int64.logor (Int64.shift_left hi 1) lo in
  Int64.to_int (Int64.rem raw m)

(** MINSTD Linear Congruential Generator using Int64 to match JS exactness
    across platforms. *)
let next_random (x : int) : int =
  let x64 = Int64.of_int x in
  Int64.to_int (Int64.rem (Int64.mul a x64) m)
