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

let map_reaction (target_aura : Aura.t) (dmg_type : Damage_type.t) :
    Aura.t * Reaction.t option =
  match dmg_type with
  | Physical | Piercing | Heal -> (target_aura, None)
  | Cryo -> (
      match target_aura with
      | None | Cryo -> (Cryo, None)
      | Hydro -> (None, Some Frozen)
      | Pyro -> (None, Some Melt)
      | Electro -> (None, Some Superconduct)
      | Dendro -> (CryoDendro, None)
      | CryoDendro -> (CryoDendro, None))
  | Hydro -> (
      match target_aura with
      | None | Hydro -> (Hydro, None)
      | Cryo -> (None, Some Frozen)
      | Pyro -> (None, Some Vaporize)
      | Electro -> (None, Some ElectroCharged)
      | Dendro -> (None, Some Bloom)
      | CryoDendro -> (Dendro, Some Frozen))
  | Pyro -> (
      match target_aura with
      | None | Pyro -> (Pyro, None)
      | Cryo -> (None, Some Melt)
      | Hydro -> (None, Some Vaporize)
      | Electro -> (None, Some Overloaded)
      | Dendro -> (None, Some Burning)
      | CryoDendro -> (Dendro, Some Melt))
  | Electro -> (
      match target_aura with
      | None | Electro -> (Electro, None)
      | Cryo -> (None, Some Superconduct)
      | Hydro -> (None, Some ElectroCharged)
      | Pyro -> (None, Some Overloaded)
      | Dendro -> (None, Some Quicken)
      | CryoDendro -> (Dendro, Some Superconduct))
  | Anemo -> (
      match target_aura with
      | None -> (None, None)
      | Cryo -> (None, Some SwirlCryo)
      | Hydro -> (None, Some SwirlHydro)
      | Pyro -> (None, Some SwirlPyro)
      | Electro -> (None, Some SwirlElectro)
      | Dendro -> (Dendro, None)
      | CryoDendro -> (Dendro, Some SwirlCryo))
  | Geo -> (
      match target_aura with
      | None -> (None, None)
      | Cryo -> (None, Some CrystallizeCryo)
      | Hydro -> (None, Some CrystallizeHydro)
      | Pyro -> (None, Some CrystallizePyro)
      | Electro -> (None, Some CrystallizeElectro)
      | Dendro -> (Dendro, None)
      | CryoDendro -> (Dendro, Some CrystallizeCryo))
  | Dendro -> (
      match target_aura with
      | None | Dendro -> (Dendro, None)
      | Cryo -> (CryoDendro, None)
      | Hydro -> (None, Some Bloom)
      | Pyro -> (None, Some Burning)
      | Electro -> (None, Some Quicken)
      | CryoDendro -> (CryoDendro, None))

let lunar_remapping (r : Reaction.t) : Reaction.t =
  match r with
  | ElectroCharged -> LunarElectroCharged
  | Bloom -> LunarBloom
  | CrystallizeHydro -> LunarCrystallizeHydro
  | _ -> r

let reaction_relatives (r : Reaction.t) : Damage_type.t * Damage_type.t =
  match r with
  | Melt -> (Pyro, Cryo)
  | Vaporize -> (Pyro, Hydro)
  | Overloaded -> (Pyro, Electro)
  | Superconduct -> (Cryo, Electro)
  | ElectroCharged | LunarElectroCharged -> (Hydro, Electro)
  | Frozen -> (Cryo, Hydro)
  | SwirlCryo -> (Cryo, Anemo)
  | SwirlHydro -> (Hydro, Anemo)
  | SwirlPyro -> (Pyro, Anemo)
  | SwirlElectro -> (Electro, Anemo)
  | CrystallizeCryo -> (Cryo, Geo)
  | CrystallizeHydro | LunarCrystallizeHydro -> (Hydro, Geo)
  | CrystallizePyro -> (Pyro, Geo)
  | CrystallizeElectro -> (Electro, Geo)
  | Burning -> (Pyro, Dendro)
  | Bloom | LunarBloom -> (Dendro, Hydro)
  | Quicken -> (Dendro, Electro)

let get_reaction ~(damage_type : Damage_type.t) ~(target_aura : Aura.t)
    ~(enabled_lunar_reactions : Lunar_reaction.t list) :
    Aura.t * Reaction.t option =
  let new_aura, base_reaction = map_reaction target_aura damage_type in
  match base_reaction with
  | None -> (new_aura, None)
  | Some r ->
      let lunar = lunar_remapping r in
      let is_enabled =
        List.exists
          (fun lr -> Reaction.equal (Lunar_reaction.to_reaction lr) lunar)
          enabled_lunar_reactions
      in
      (new_aura, Some (if is_enabled then lunar else r))

let is_reaction_related_to ~(damage_type : Damage_type.t)
    ~(target_aura : Aura.t) (target : Damage_type.t) : bool =
  let _, reaction =
    get_reaction ~damage_type ~target_aura ~enabled_lunar_reactions:[]
  in
  match reaction with
  | None -> false
  | Some r ->
      let a, b = reaction_relatives r in
      Damage_type.equal a target || Damage_type.equal b target

let get_swirled_element (r : Reaction.t option) : Damage_type.t option =
  match r with
  | Some SwirlCryo -> Some Cryo
  | Some SwirlElectro -> Some Electro
  | Some SwirlHydro -> Some Hydro
  | Some SwirlPyro -> Some Pyro
  | _ -> None

let reaction_damage_bonus (r : Reaction.t option) : int =
  match r with
  | Some (Melt | Vaporize | Overloaded) -> 2
  | Some
      ( Superconduct | ElectroCharged | Frozen | CrystallizeCryo
      | CrystallizeHydro | CrystallizePyro | CrystallizeElectro | Burning
      | Bloom | Quicken | LunarBloom | LunarCrystallizeHydro ) ->
      1
  | Some
      (SwirlCryo | SwirlHydro | SwirlPyro | SwirlElectro | LunarElectroCharged)
  | None ->
      0
