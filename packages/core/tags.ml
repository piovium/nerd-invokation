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

type element_tag = Cryo | Hydro | Pyro | Electro | Anemo | Geo | Dendro
[@@deriving show, eq, ord]

type weapon_tag = Sword | Claymore | Pole | Catalyst | Bow | Other_weapon
[@@deriving show, eq, ord]

type nation_tag =
  | Mondstadt
  | Liyue
  | Inazuma
  | Sumeru
  | Fontaine
  | Natlan
  | Nodkrai
  | Fatui
  | Eremite
  | Monster
  | Hilichurl
  | Sacread
  | Calamity
[@@deriving show, eq, ord]

type arkhe_tag = Pneuma | Ousia [@@deriving show, eq, ord]

type character_tag =
  | Element of element_tag
  | Weapon of weapon_tag
  | Nation of nation_tag
  | Arkhe of arkhe_tag
[@@deriving show, eq, ord]

type entity_type =
  | Event_card
  | Status
  | Combat_status
  | Equipment
  | Support
  | Summon
[@@deriving show, eq, ord]

type any_entity_type = Character | Attachment | Entity of entity_type
[@@deriving show, eq, ord]

type entity_tag =
  (* Common *)
  | Shield
  | Barrier
  | Normal_as_plunging
  (* Card *)
  | Legend
  | Action
  | Food
  | Resonance
  | Abyss
  | Hexenzirkel
  (* Status *)
  | Bond_of_life
  | Disable_skill
  | Immune_control
  | Preparing_skill
  | Nightsouls_blessing
  (* Combat status *)
  | Event_effectless
  (* Equipment *)
  | Talent
  | Artifact
  | Technique
  | Weapon_equip
  | Weapon_sword
  | Weapon_claymore
  | Weapon_pole
  | Weapon_catalyst
  | Weapon_bow
  (* Support *)
  | Ally
  | Place
  | Item
  | Blessing
  | Adventure_spot
  (* Attachment *)
  | Conductive
  (* Character tags also usable in uniform queries *)
  | Char_element of element_tag
  | Char_weapon of weapon_tag
  | Char_nation of nation_tag
  | Char_arkhe of arkhe_tag
[@@deriving show, eq, ord]

let character_tag_to_entity_tag : character_tag -> entity_tag = function
  | Element e -> Char_element e
  | Weapon w -> Char_weapon w
  | Nation n -> Char_nation n
  | Arkhe a -> Char_arkhe a

let element_tag_to_dice : element_tag -> Dice_type.t = function
  | Cryo -> Cryo
  | Hydro -> Hydro
  | Pyro -> Pyro
  | Electro -> Electro
  | Anemo -> Anemo
  | Geo -> Geo
  | Dendro -> Dendro

let element_tag_of_string = function
  | "cryo" -> Some Cryo
  | "hydro" -> Some Hydro
  | "pyro" -> Some Pyro
  | "electro" -> Some Electro
  | "anemo" -> Some Anemo
  | "geo" -> Some Geo
  | "dendro" -> Some Dendro
  | _ -> None

let entity_tag_to_string = function
  | Shield -> "shield"
  | Barrier -> "barrier"
  | Normal_as_plunging -> "normalAsPlunging"
  | Legend -> "legend"
  | Action -> "action"
  | Food -> "food"
  | Resonance -> "resonance"
  | Abyss -> "abyss"
  | Hexenzirkel -> "hexenzirkel"
  | Bond_of_life -> "bondOfLife"
  | Disable_skill -> "disableSkill"
  | Immune_control -> "immuneControl"
  | Preparing_skill -> "preparingSkill"
  | Nightsouls_blessing -> "nightsoulsBlessing"
  | Event_effectless -> "eventEffectless"
  | Talent -> "talent"
  | Artifact -> "artifact"
  | Technique -> "technique"
  | Weapon_equip -> "weapon"
  | Weapon_sword -> "sword"
  | Weapon_claymore -> "claymore"
  | Weapon_pole -> "pole"
  | Weapon_catalyst -> "catalyst"
  | Weapon_bow -> "bow"
  | Ally -> "ally"
  | Place -> "place"
  | Item -> "item"
  | Blessing -> "blessing"
  | Adventure_spot -> "adventureSpot"
  | Conductive -> "conductive"
  | Char_element Cryo -> "cryo"
  | Char_element Hydro -> "hydro"
  | Char_element Pyro -> "pyro"
  | Char_element Electro -> "electro"
  | Char_element Anemo -> "anemo"
  | Char_element Geo -> "geo"
  | Char_element Dendro -> "dendro"
  | Char_weapon Sword -> "sword"
  | Char_weapon Claymore -> "claymore"
  | Char_weapon Pole -> "pole"
  | Char_weapon Catalyst -> "catalyst"
  | Char_weapon Bow -> "bow"
  | Char_weapon Other_weapon -> "otherWeapon"
  | Char_nation Mondstadt -> "mondstadt"
  | Char_nation Liyue -> "liyue"
  | Char_nation Inazuma -> "inazuma"
  | Char_nation Sumeru -> "sumeru"
  | Char_nation Fontaine -> "fontaine"
  | Char_nation Natlan -> "natlan"
  | Char_nation Nodkrai -> "nodkrai"
  | Char_nation Fatui -> "fatui"
  | Char_nation Eremite -> "eremite"
  | Char_nation Monster -> "monster"
  | Char_nation Hilichurl -> "hilichurl"
  | Char_nation Sacread -> "sacread"
  | Char_nation Calamity -> "calamity"
  | Char_arkhe Pneuma -> "pneuma"
  | Char_arkhe Ousia -> "ousia"

let entity_tag_of_string = function
  | "shield" -> Some Shield
  | "barrier" -> Some Barrier
  | "normalAsPlunging" -> Some Normal_as_plunging
  | "legend" -> Some Legend
  | "action" -> Some Action
  | "food" -> Some Food
  | "resonance" -> Some Resonance
  | "abyss" -> Some Abyss
  | "hexenzirkel" -> Some Hexenzirkel
  | "bondOfLife" -> Some Bond_of_life
  | "disableSkill" -> Some Disable_skill
  | "immuneControl" -> Some Immune_control
  | "preparingSkill" -> Some Preparing_skill
  | "nightsoulsBlessing" -> Some Nightsouls_blessing
  | "eventEffectless" -> Some Event_effectless
  | "talent" -> Some Talent
  | "artifact" -> Some Artifact
  | "technique" -> Some Technique
  | "weapon" -> Some Weapon_equip
  | "ally" -> Some Ally
  | "place" -> Some Place
  | "item" -> Some Item
  | "blessing" -> Some Blessing
  | "adventureSpot" -> Some Adventure_spot
  | "conductive" -> Some Conductive
  | "cryo" -> Some (Char_element Cryo)
  | "hydro" -> Some (Char_element Hydro)
  | "pyro" -> Some (Char_element Pyro)
  | "electro" -> Some (Char_element Electro)
  | "anemo" -> Some (Char_element Anemo)
  | "geo" -> Some (Char_element Geo)
  | "dendro" -> Some (Char_element Dendro)
  | "sword" -> Some (Char_weapon Sword)
  | "claymore" -> Some (Char_weapon Claymore)
  | "pole" -> Some (Char_weapon Pole)
  | "catalyst" -> Some (Char_weapon Catalyst)
  | "bow" -> Some (Char_weapon Bow)
  | "otherWeapon" -> Some (Char_weapon Other_weapon)
  | "mondstadt" -> Some (Char_nation Mondstadt)
  | "liyue" -> Some (Char_nation Liyue)
  | "inazuma" -> Some (Char_nation Inazuma)
  | "sumeru" -> Some (Char_nation Sumeru)
  | "fontaine" -> Some (Char_nation Fontaine)
  | "natlan" -> Some (Char_nation Natlan)
  | "nodkrai" -> Some (Char_nation Nodkrai)
  | "fatui" -> Some (Char_nation Fatui)
  | "eremite" -> Some (Char_nation Eremite)
  | "monster" -> Some (Char_nation Monster)
  | "hilichurl" -> Some (Char_nation Hilichurl)
  | "sacread" -> Some (Char_nation Sacread)
  | "calamity" -> Some (Char_nation Calamity)
  | "pneuma" -> Some (Char_arkhe Pneuma)
  | "ousia" -> Some (Char_arkhe Ousia)
  | _ -> None

let entity_type_to_string = function
  | Event_card -> "eventCard"
  | Status -> "status"
  | Combat_status -> "combatStatus"
  | Equipment -> "equipment"
  | Support -> "support"
  | Summon -> "summon"

let any_entity_type_to_string = function
  | Character -> "character"
  | Attachment -> "attachment"
  | Entity et -> entity_type_to_string et

let any_entity_type_of_string = function
  | "character" -> Some Character
  | "attachment" -> Some Attachment
  | "eventCard" -> Some (Entity Event_card)
  | "status" -> Some (Entity Status)
  | "combatStatus" -> Some (Entity Combat_status)
  | "equipment" -> Some (Entity Equipment)
  | "support" -> Some (Entity Support)
  | "summon" -> Some (Entity Summon)
  | _ -> None

let default_variable_lower_bound = -2147483648
let default_variable_upper_bound = 2147483647

type variable_recreate_behavior =
  | Default
  | Overwrite
  | Keep
  | Take_max
  | Append of { append_limit : int; append_value : int }
[@@deriving show, eq]

type variable_config = {
  initial_value : int;
  lower_bound : int;
  upper_bound : int;
  recreate_behavior : variable_recreate_behavior;
}
[@@deriving show, eq]

let create_variable ?(force_overwrite = false) initial_value =
  {
    initial_value;
    lower_bound = default_variable_lower_bound;
    upper_bound = default_variable_upper_bound;
    recreate_behavior = (if force_overwrite then Overwrite else Default);
  }

let clamp_variable value cfg = min cfg.upper_bound (max cfg.lower_bound value)

let usage_per_round_variable_names =
  [
    "usagePerRound";
    "usagePerRound1";
    "usagePerRound2";
    "usagePerRound3";
    "usagePerRound4";
    "usagePerRound5";
    "usagePerRound6";
    "usagePerRound7";
    "usagePerRound8";
    "usagePerRound9";
    "usagePerRound10";
    "usagePerRound11";
    "usagePerRound12";
    "usagePerRound13";
    "usagePerRound14";
    "usagePerRound15";
  ]

let variables_with_change_events = [ "usage"; "nightsoul"; "effect" ]

type custom_event = { ce_id : int; ce_name : string; ce_inline : bool }
[@@deriving show, eq]

let next_custom_event_id = ref 0

let custom_event ?(inline = false) name =
  incr next_custom_event_id;
  { ce_id = !next_custom_event_id; ce_name = name; ce_inline = inline }
