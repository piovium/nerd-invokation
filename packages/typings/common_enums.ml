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

module Player_id = struct
  type t = P0 | P1 [@@deriving show, eq, ord]

  let flip = function P0 -> P1 | P1 -> P0
  let to_int = function P0 -> 0 | P1 -> 1
  let of_int = function 0 -> Some P0 | 1 -> Some P1 | _ -> None

  let of_int_exn = function
    | 0 -> P0
    | 1 -> P1
    | n -> invalid_arg (Printf.sprintf "Player_id.of_int_exn: invalid %d" n)
end

(** Actual rolled elemental dice on a player's board. *)
module Dice_type = struct
  type t = Cryo | Hydro | Pyro | Electro | Anemo | Geo | Dendro | Omni
  [@@deriving show, eq, ord]

  let all = [ Cryo; Hydro; Pyro; Electro; Anemo; Geo; Dendro; Omni ]
  let elements = [ Cryo; Hydro; Pyro; Electro; Anemo; Geo; Dendro ]

  let to_int = function
    | Cryo -> 1
    | Hydro -> 2
    | Pyro -> 3
    | Electro -> 4
    | Anemo -> 5
    | Geo -> 6
    | Dendro -> 7
    | Omni -> 8

  let of_int = function
    | 1 -> Some Cryo
    | 2 -> Some Hydro
    | 3 -> Some Pyro
    | 4 -> Some Electro
    | 5 -> Some Anemo
    | 6 -> Some Geo
    | 7 -> Some Dendro
    | 8 -> Some Omni
    | _ -> None

  let of_int_exn n =
    match of_int n with
    | Some d -> d
    | None -> invalid_arg (Printf.sprintf "Dice_type.of_int_exn: invalid %d" n)

  let to_proto : t -> Enums.DiceType.t = function
    | Cryo -> DICE_TYPE_CRYO
    | Hydro -> DICE_TYPE_HYDRO
    | Pyro -> DICE_TYPE_PYRO
    | Electro -> DICE_TYPE_ELECTRO
    | Anemo -> DICE_TYPE_ANEMO
    | Geo -> DICE_TYPE_GEO
    | Dendro -> DICE_TYPE_DENDRO
    | Omni -> DICE_TYPE_OMNI

  let of_proto : Enums.DiceType.t -> t option = function
    | DICE_TYPE_UNSPECIFIED -> None
    | DICE_TYPE_CRYO -> Some Cryo
    | DICE_TYPE_HYDRO -> Some Hydro
    | DICE_TYPE_PYRO -> Some Pyro
    | DICE_TYPE_ELECTRO -> Some Electro
    | DICE_TYPE_ANEMO -> Some Anemo
    | DICE_TYPE_GEO -> Some Geo
    | DICE_TYPE_DENDRO -> Some Dendro
    | DICE_TYPE_OMNI -> Some Omni
end

(** Keys used in dice/cost requirements. Note: Omni in Dice_type shares code 8
    with Aligned here. *)
module Dice_req_type = struct
  type t =
    | Void
    | Cryo
    | Hydro
    | Pyro
    | Electro
    | Anemo
    | Geo
    | Dendro
    | Aligned
    | Energy
    | Legend
  [@@deriving show, eq, ord]

  let to_int = function
    | Void -> 0
    | Cryo -> 1
    | Hydro -> 2
    | Pyro -> 3
    | Electro -> 4
    | Anemo -> 5
    | Geo -> 6
    | Dendro -> 7
    | Aligned -> 8
    | Energy -> 9
    | Legend -> 10

  let of_int = function
    | 0 -> Some Void
    | 1 -> Some Cryo
    | 2 -> Some Hydro
    | 3 -> Some Pyro
    | 4 -> Some Electro
    | 5 -> Some Anemo
    | 6 -> Some Geo
    | 7 -> Some Dendro
    | 8 -> Some Aligned
    | 9 -> Some Energy
    | 10 -> Some Legend
    | _ -> None

  let of_dice_type : Dice_type.t -> t = function
    | Cryo -> Cryo
    | Hydro -> Hydro
    | Pyro -> Pyro
    | Electro -> Electro
    | Anemo -> Anemo
    | Geo -> Geo
    | Dendro -> Dendro
    | Omni -> Aligned

  let to_dice_type : t -> Dice_type.t option = function
    | Cryo -> Some Cryo
    | Hydro -> Some Hydro
    | Pyro -> Some Pyro
    | Electro -> Some Electro
    | Anemo -> Some Anemo
    | Geo -> Some Geo
    | Dendro -> Some Dendro
    | Aligned -> Some Omni
    | Void | Energy | Legend -> None

  let to_proto : t -> Enums.DiceRequirementType.t = function
    | Void -> DICE_REQUIREMENT_TYPE_VOID
    | Cryo -> DICE_REQUIREMENT_TYPE_CRYO
    | Hydro -> DICE_REQUIREMENT_TYPE_HYDRO
    | Pyro -> DICE_REQUIREMENT_TYPE_PYRO
    | Electro -> DICE_REQUIREMENT_TYPE_ELECTRO
    | Anemo -> DICE_REQUIREMENT_TYPE_ANEMO
    | Geo -> DICE_REQUIREMENT_TYPE_GEO
    | Dendro -> DICE_REQUIREMENT_TYPE_DENDRO
    | Aligned -> DICE_REQUIREMENT_TYPE_ALIGNED
    | Energy -> DICE_REQUIREMENT_TYPE_ENERGY
    | Legend -> DICE_REQUIREMENT_TYPE_LEGEND

  let of_proto : Enums.DiceRequirementType.t -> t = function
    | DICE_REQUIREMENT_TYPE_VOID -> Void
    | DICE_REQUIREMENT_TYPE_CRYO -> Cryo
    | DICE_REQUIREMENT_TYPE_HYDRO -> Hydro
    | DICE_REQUIREMENT_TYPE_PYRO -> Pyro
    | DICE_REQUIREMENT_TYPE_ELECTRO -> Electro
    | DICE_REQUIREMENT_TYPE_ANEMO -> Anemo
    | DICE_REQUIREMENT_TYPE_GEO -> Geo
    | DICE_REQUIREMENT_TYPE_DENDRO -> Dendro
    | DICE_REQUIREMENT_TYPE_ALIGNED -> Aligned
    | DICE_REQUIREMENT_TYPE_ENERGY -> Energy
    | DICE_REQUIREMENT_TYPE_LEGEND -> Legend
end

module Damage_type = struct
  type t =
    | Physical
    | Cryo
    | Hydro
    | Pyro
    | Electro
    | Anemo
    | Geo
    | Dendro
    | Piercing
    | Heal
  [@@deriving show, eq, ord]

  let to_int = function
    | Physical -> 0
    | Cryo -> 1
    | Hydro -> 2
    | Pyro -> 3
    | Electro -> 4
    | Anemo -> 5
    | Geo -> 6
    | Dendro -> 7
    | Piercing -> 8
    | Heal -> 9

  let of_int = function
    | 0 -> Some Physical
    | 1 -> Some Cryo
    | 2 -> Some Hydro
    | 3 -> Some Pyro
    | 4 -> Some Electro
    | 5 -> Some Anemo
    | 6 -> Some Geo
    | 7 -> Some Dendro
    | 8 -> Some Piercing
    | 9 -> Some Heal
    | _ -> None

  let to_proto : t -> Enums.DamageType.t = function
    | Physical -> DAMAGE_TYPE_PHYSICAL
    | Cryo -> DAMAGE_TYPE_CRYO
    | Hydro -> DAMAGE_TYPE_HYDRO
    | Pyro -> DAMAGE_TYPE_PYRO
    | Electro -> DAMAGE_TYPE_ELECTRO
    | Anemo -> DAMAGE_TYPE_ANEMO
    | Geo -> DAMAGE_TYPE_GEO
    | Dendro -> DAMAGE_TYPE_DENDRO
    | Piercing -> DAMAGE_TYPE_PIERCING
    | Heal -> DAMAGE_TYPE_HEAL

  let of_proto : Enums.DamageType.t -> t = function
    | DAMAGE_TYPE_PHYSICAL -> Physical
    | DAMAGE_TYPE_CRYO -> Cryo
    | DAMAGE_TYPE_HYDRO -> Hydro
    | DAMAGE_TYPE_PYRO -> Pyro
    | DAMAGE_TYPE_ELECTRO -> Electro
    | DAMAGE_TYPE_ANEMO -> Anemo
    | DAMAGE_TYPE_GEO -> Geo
    | DAMAGE_TYPE_DENDRO -> Dendro
    | DAMAGE_TYPE_PIERCING -> Piercing
    | DAMAGE_TYPE_HEAL -> Heal
end

module Aura = struct
  type t = None | Cryo | Hydro | Pyro | Electro | Dendro | CryoDendro
  [@@deriving show, eq, ord]

  let to_int = function
    | None -> 0
    | Cryo -> 1
    | Hydro -> 2
    | Pyro -> 3
    | Electro -> 4
    | Dendro -> 7
    | CryoDendro -> 0x71

  let of_int = function
    | 0 -> Some None
    | 1 -> Some Cryo
    | 2 -> Some Hydro
    | 3 -> Some Pyro
    | 4 -> Some Electro
    | 7 -> Some Dendro
    | 0x71 -> Some CryoDendro
    | _ -> Option.none

  let to_proto : t -> Enums.AuraType.t = function
    | None -> AURA_TYPE_NONE
    | Cryo -> AURA_TYPE_CRYO
    | Hydro -> AURA_TYPE_HYDRO
    | Pyro -> AURA_TYPE_PYRO
    | Electro -> AURA_TYPE_ELECTRO
    | Dendro -> AURA_TYPE_DENDRO
    | CryoDendro -> AURA_TYPE_CRYO_DENDRO

  let of_proto : Enums.AuraType.t -> t = function
    | AURA_TYPE_NONE -> None
    | AURA_TYPE_CRYO -> Cryo
    | AURA_TYPE_HYDRO -> Hydro
    | AURA_TYPE_PYRO -> Pyro
    | AURA_TYPE_ELECTRO -> Electro
    | AURA_TYPE_DENDRO -> Dendro
    | AURA_TYPE_CRYO_DENDRO -> CryoDendro
end

module Reaction = struct
  type t =
    | Melt
    | Vaporize
    | Overloaded
    | Superconduct
    | ElectroCharged
    | Frozen
    | SwirlCryo
    | SwirlHydro
    | SwirlPyro
    | SwirlElectro
    | CrystallizeCryo
    | CrystallizeHydro
    | CrystallizePyro
    | CrystallizeElectro
    | Burning
    | Bloom
    | Quicken
    | LunarElectroCharged
    | LunarBloom
    | LunarCrystallizeHydro
  [@@deriving show, eq, ord]

  let to_int = function
    | Melt -> 101
    | Vaporize -> 102
    | Overloaded -> 103
    | Superconduct -> 104
    | ElectroCharged -> 105
    | Frozen -> 106
    | SwirlCryo -> 107
    | SwirlHydro -> 108
    | SwirlPyro -> 109
    | SwirlElectro -> 110
    | CrystallizeCryo -> 111
    | CrystallizeHydro -> 112
    | CrystallizePyro -> 113
    | CrystallizeElectro -> 114
    | Burning -> 115
    | Bloom -> 116
    | Quicken -> 117
    | LunarElectroCharged -> 3001
    | LunarBloom -> 3002
    | LunarCrystallizeHydro -> 3003

  let to_proto : t -> Enums.ReactionType.t = function
    | Melt -> REACTION_TYPE_MELT
    | Vaporize -> REACTION_TYPE_VAPORIZE
    | Overloaded -> REACTION_TYPE_OVERLOADED
    | Superconduct -> REACTION_TYPE_SUPERCONDUCT
    | ElectroCharged -> REACTION_TYPE_ELECTRO_CHARGED
    | Frozen -> REACTION_TYPE_FROZEN
    | SwirlCryo -> REACTION_TYPE_SWIRL_CRYO
    | SwirlHydro -> REACTION_TYPE_SWIRL_HYDRO
    | SwirlPyro -> REACTION_TYPE_SWIRL_PYRO
    | SwirlElectro -> REACTION_TYPE_SWIRL_ELECTRO
    | CrystallizeCryo -> REACTION_TYPE_CRYSTALLIZE_CRYO
    | CrystallizeHydro -> REACTION_TYPE_CRYSTALLIZE_HYDRO
    | CrystallizePyro -> REACTION_TYPE_CRYSTALLIZE_PYRO
    | CrystallizeElectro -> REACTION_TYPE_CRYSTALLIZE_ELECTRO
    | Burning -> REACTION_TYPE_BURNING
    | Bloom -> REACTION_TYPE_BLOOM
    | Quicken -> REACTION_TYPE_QUICKEN
    | LunarElectroCharged -> REACTION_TYPE_LUNAR_ELECTRO_CHARGED
    | LunarBloom -> REACTION_TYPE_LUNAR_BLOOM
    | LunarCrystallizeHydro -> REACTION_TYPE_LUNAR_CRYSTALLIZE_HYDRO

  let of_proto : Enums.ReactionType.t -> t option = function
    | REACTION_TYPE_UNSPECIFIED -> None
    | REACTION_TYPE_MELT -> Some Melt
    | REACTION_TYPE_VAPORIZE -> Some Vaporize
    | REACTION_TYPE_OVERLOADED -> Some Overloaded
    | REACTION_TYPE_SUPERCONDUCT -> Some Superconduct
    | REACTION_TYPE_ELECTRO_CHARGED -> Some ElectroCharged
    | REACTION_TYPE_FROZEN -> Some Frozen
    | REACTION_TYPE_SWIRL_CRYO -> Some SwirlCryo
    | REACTION_TYPE_SWIRL_HYDRO -> Some SwirlHydro
    | REACTION_TYPE_SWIRL_PYRO -> Some SwirlPyro
    | REACTION_TYPE_SWIRL_ELECTRO -> Some SwirlElectro
    | REACTION_TYPE_CRYSTALLIZE_CRYO -> Some CrystallizeCryo
    | REACTION_TYPE_CRYSTALLIZE_HYDRO -> Some CrystallizeHydro
    | REACTION_TYPE_CRYSTALLIZE_PYRO -> Some CrystallizePyro
    | REACTION_TYPE_CRYSTALLIZE_ELECTRO -> Some CrystallizeElectro
    | REACTION_TYPE_BURNING -> Some Burning
    | REACTION_TYPE_BLOOM -> Some Bloom
    | REACTION_TYPE_QUICKEN -> Some Quicken
    | REACTION_TYPE_LUNAR_ELECTRO_CHARGED -> Some LunarElectroCharged
    | REACTION_TYPE_LUNAR_BLOOM -> Some LunarBloom
    | REACTION_TYPE_LUNAR_CRYSTALLIZE_HYDRO -> Some LunarCrystallizeHydro
end

module Lunar_reaction = struct
  type t = LunarElectroCharged | LunarBloom | LunarCrystallizeHydro
  [@@deriving show, eq, ord]

  let to_reaction : t -> Reaction.t = function
    | LunarElectroCharged -> LunarElectroCharged
    | LunarBloom -> LunarBloom
    | LunarCrystallizeHydro -> LunarCrystallizeHydro
end

module Action_validity = struct
  type t =
    | Valid
    | ConditionNotMet
    | NoTarget
    | NoDice
    | NoEnergy
    | Disabled
    | NoLegend
  [@@deriving show, eq, ord]

  let to_proto : t -> Rpc.ActionValidity.t = function
    | Valid -> ACTION_VALIDITY_VALID
    | ConditionNotMet -> ACTION_VALIDITY_CONDITION_NOT_MET
    | NoTarget -> ACTION_VALIDITY_NO_TARGET
    | NoDice -> ACTION_VALIDITY_NO_DICE
    | NoEnergy -> ACTION_VALIDITY_NO_ENERGY
    | Disabled -> ACTION_VALIDITY_DISABLED
    | NoLegend -> ACTION_VALIDITY_NO_LEGEND

  let of_proto : Rpc.ActionValidity.t -> t = function
    | ACTION_VALIDITY_VALID -> Valid
    | ACTION_VALIDITY_CONDITION_NOT_MET -> ConditionNotMet
    | ACTION_VALIDITY_NO_TARGET -> NoTarget
    | ACTION_VALIDITY_NO_DICE -> NoDice
    | ACTION_VALIDITY_NO_ENERGY -> NoEnergy
    | ACTION_VALIDITY_DISABLED -> Disabled
    | ACTION_VALIDITY_NO_LEGEND -> NoLegend
end

let character_tag_shield = 1 lsl 0
let character_tag_barrier = 1 lsl 1
let character_tag_disable_skill = 1 lsl 2
let character_tag_nightsouls_blessing = 1 lsl 3
let character_tag_bond_of_life = 1 lsl 4
let card_tag_abyss = 1 lsl 0
let card_tag_conductive = 1 lsl 1
