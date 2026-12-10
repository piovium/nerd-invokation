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
module Proto = Nerd_typings.Proto
module StrMap = CCMap.Make (String)
module IntMap = CCMap.Make (Int)

type variables = int StrMap.t

type entity_area =
  | Area_combat_statuses of Player_id.t
  | Area_supports of Player_id.t
  | Area_summons of Player_id.t
  | Area_removed_entities of Player_id.t
  | Area_pile of { who : Player_id.t; card_id : int }
  | Area_hands of { who : Player_id.t; card_id : int }
  | Area_characters of { who : Player_id.t; character_id : int }
[@@deriving show, eq]

let area_who = function
  | Area_combat_statuses who
  | Area_supports who
  | Area_summons who
  | Area_removed_entities who
  | Area_pile { who; _ }
  | Area_hands { who; _ }
  | Area_characters { who; _ } ->
      who

let stringify_entity_area = function
  | Area_characters { who; character_id } ->
      Printf.sprintf "character (%d) of player %d" character_id
        (Player_id.to_int who)
  | Area_hands { who; card_id } ->
      let id_part =
        if card_id <> 0 then Printf.sprintf " (%d)" card_id else ""
      in
      Printf.sprintf "hands%s of player %d" id_part (Player_id.to_int who)
  | Area_pile { who; card_id } ->
      let id_part =
        if card_id <> 0 then Printf.sprintf " (%d)" card_id else ""
      in
      Printf.sprintf "pile%s of player %d" id_part (Player_id.to_int who)
  | Area_combat_statuses who ->
      Printf.sprintf "combatStatuses of player %d" (Player_id.to_int who)
  | Area_supports who ->
      Printf.sprintf "supports of player %d" (Player_id.to_int who)
  | Area_summons who ->
      Printf.sprintf "summons of player %d" (Player_id.to_int who)
  | Area_removed_entities who ->
      Printf.sprintf "removedEntities of player %d" (Player_id.to_int who)

type entry_status = Settled | Pending | Pending_from_drawn
[@@deriving show, eq]

type plunging_status = Plunging_none | Plunging_eligible | Plunging_consumed
[@@deriving show, eq]

type phase_type = Init_hands | Init_actives | Roll | Action | End | Game_end
[@@deriving show, eq]

let phase_type_to_string = function
  | Init_hands -> "initHands"
  | Init_actives -> "initActives"
  | Roll -> "roll"
  | Action -> "action"
  | End -> "end"
  | Game_end -> "gameEnd"

type insufficient_dice_behavior = Throw | Skip_consume | Skip_action
[@@deriving show, eq]

type game_config = {
  random_seed : int;
  initial_hands_count : int;
  max_hands_count : int;
  max_pile_count : int;
  max_rounds_count : int;
  max_supports_count : int;
  max_summons_count : int;
  adventure_spot_candidates_count : int;
  initial_dice_count : int;
  max_dice_count : int;
  unexpected_insufficient_dice : insufficient_dice_behavior;
  host_who : Player_id.t;
  host_related_execution : bool;
  random_element_includes_omni : bool;
}
[@@deriving show, eq]

let default_game_config () =
  {
    random_seed = Random.random_seed ();
    initial_hands_count = 5;
    max_hands_count = 10;
    max_pile_count = 200;
    max_rounds_count = 15;
    max_supports_count = 4;
    max_summons_count = 4;
    adventure_spot_candidates_count = 5;
    initial_dice_count = 8;
    max_dice_count = 16;
    unexpected_insufficient_dice = Skip_consume;
    host_who = P0;
    host_related_execution = false;
    random_element_includes_omni = false;
  }

type default_recreate_behavior = Recreate_overwrite | Recreate_take_max
[@@deriving show, eq]

type version_behavior = {
  default_recreate_behavior : default_recreate_behavior;
  food_omit_injured_only : bool;
  discard_max_cost_hands_abort_preview : bool;
  dice_cost_apply_attachments : bool;
}
[@@deriving show, eq]

let get_version_behavior (version : Version.t) : version_behavior =
  {
    default_recreate_behavior =
      (if Version.lt version Version.V3_5_0 then Recreate_overwrite
       else Recreate_take_max);
    food_omit_injured_only = Version.ge version Version.V6_1_0;
    discard_max_cost_hands_abort_preview = Version.ge version Version.V6_1_0;
    dice_cost_apply_attachments = Version.ge version Version.V6_4_0;
  }

type common_skill_type = Normal | Elemental | Burst | Technique
[@@deriving show, eq]

type skill_type = Common of common_skill_type | Play_card
[@@deriving show, eq]

type owner_type =
  | Owner_entity of Tags.entity_type
  | Owner_character
  | Owner_attachment
  | Owner_extension
[@@deriving show, eq]

type heal_kind =
  | Heal_common
  | Heal_immune_defeated
  | Heal_revive
  | Heal_distribution
  | Heal_increase_max_health
[@@deriving show, eq]

type move_entity_reason =
  | Move_switch
  | Move_draw
  | Move_undraw
  | Move_steal
  | Move_swap
  | Move_equip
  | Move_create_support
  | Move_unequip
  | Move_unsupport
  | Move_unspecified
[@@deriving show, eq]

let move_entity_reason_to_string = function
  | Move_switch -> "switch"
  | Move_draw -> "draw"
  | Move_undraw -> "undraw"
  | Move_steal -> "steal"
  | Move_swap -> "swap"
  | Move_equip -> "equip"
  | Move_create_support -> "createSupport"
  | Move_unequip -> "unequip"
  | Move_unsupport -> "unsupport"
  | Move_unspecified -> "unspecified"

type remove_entity_reason =
  | Remove_discarded
  | Remove_target_of_support_played
  | Remove_event_card_played
  | Remove_event_card_drawn
  | Remove_elemental_tuning
  | Remove_overflow
  | Remove_event_card_play_no_effect
  | Remove_equip_overridden
  | Remove_equipment_replaced
  | Remove_parent_moved
  | Remove_cost_attachment_neutralized
  | Remove_selected_card_not_played
  | Remove_unspecified
[@@deriving show, eq]

let remove_entity_reason_to_string = function
  | Remove_discarded -> "discarded"
  | Remove_target_of_support_played -> "targetOfSupportPlayed"
  | Remove_event_card_played -> "eventCardPlayed"
  | Remove_event_card_drawn -> "eventCardDrawn"
  | Remove_elemental_tuning -> "elementalTuning"
  | Remove_overflow -> "overflow"
  | Remove_event_card_play_no_effect -> "eventCardPlayNoEffect"
  | Remove_equip_overridden -> "equipOverridden"
  | Remove_equipment_replaced -> "equipmentReplaced"
  | Remove_parent_moved -> "parentMoved"
  | Remove_cost_attachment_neutralized -> "costAttachmentNeutralized"
  | Remove_selected_card_not_played -> "selectedCardNotPlayed"
  | Remove_unspecified -> "unspecified"

type modify_direction = Dir_increase | Dir_decrease | Dir_none
[@@deriving show, eq]

type reset_dice_reason =
  | Dice_roll
  | Dice_consume
  | Dice_elemental_tuning
  | Dice_generate
  | Dice_convert
  | Dice_absorb
  | Dice_unspecified
[@@deriving show, eq]

type player_flag =
  | Flag_declared_end
  | Flag_has_defeated
  | Flag_can_charged
  | Flag_legend_used
  | Flag_skip_next_turn
  | Flag_defeated_switching
[@@deriving show, eq]

let player_flag_to_string = function
  | Flag_declared_end -> "declaredEnd"
  | Flag_has_defeated -> "hasDefeated"
  | Flag_can_charged -> "canCharged"
  | Flag_legend_used -> "legendUsed"
  | Flag_skip_next_turn -> "skipNextTurn"
  | Flag_defeated_switching -> "defeatedSwitching"

type attachment_modification =
  | Increase_card_cost of int
  | Decrease_card_cost of int
  | Change_card_cost_type of Dice_req_type.t
  | Change_card_tuning_target of Dice_type.t
  | Disable_card_tuning
  | Make_effectless

type special_energy_config = { variable_name : string; slot_size : int }
[@@deriving show, eq]

type conflict_with_config = { ids : int list; cross_character : bool }
[@@deriving show, eq]

type inline_event_name =
  | Ev_on_custom_event_inline
  | Ev_modify_damage_0
  | Ev_modify_damage_1
  | Ev_modify_damage_2
  | Ev_modify_damage_3
  | Ev_modify_heal_0
  | Ev_modify_heal_1
  | Ev_modify_change_variable
  | Ev_modify_reaction
  | Ev_modify_zero_health
[@@deriving show, eq]

type queued_event_name =
  | Ev_on_battle_begin
  | Ev_on_round_begin
  | Ev_on_round_end
  | Ev_modify_roll
  | Ev_on_action_phase
  | Ev_on_end_phase
  | Ev_replace_action
  | Ev_on_before_action
  | Ev_modify_action_0
  | Ev_modify_action_1
  | Ev_modify_action_2
  | Ev_modify_action_3
  | Ev_modify_action_4
  | Ev_on_action
  | Ev_on_before_use_skill
  | Ev_on_use_skill
  | Ev_on_before_play_card
  | Ev_on_play_card
  | Ev_on_declare_end
  | Ev_on_switch_active
  | Ev_on_hand_card_inserted
  | Ev_on_reaction
  | Ev_on_generate_dice
  | Ev_on_change_variable
  | Ev_on_select_card
  | Ev_on_select_option
  | Ev_on_adventure
  | Ev_on_damage_or_heal
  | Ev_on_enter
  | Ev_on_dispose
  | Ev_on_revive
  | Ev_on_custom_event
[@@deriving show, eq]

type event_name =
  | Trigger_initiative
  | Trigger_inline of inline_event_name
  | Trigger_queued of queued_event_name
[@@deriving show, eq]

let queued_event_name_to_string = function
  | Ev_on_battle_begin -> "onBattleBegin"
  | Ev_on_round_begin -> "onRoundBegin"
  | Ev_on_round_end -> "onRoundEnd"
  | Ev_modify_roll -> "modifyRoll"
  | Ev_on_action_phase -> "onActionPhase"
  | Ev_on_end_phase -> "onEndPhase"
  | Ev_replace_action -> "replaceAction"
  | Ev_on_before_action -> "onBeforeAction"
  | Ev_modify_action_0 -> "modifyAction0"
  | Ev_modify_action_1 -> "modifyAction1"
  | Ev_modify_action_2 -> "modifyAction2"
  | Ev_modify_action_3 -> "modifyAction3"
  | Ev_modify_action_4 -> "modifyAction4"
  | Ev_on_action -> "onAction"
  | Ev_on_before_use_skill -> "onBeforeUseSkill"
  | Ev_on_use_skill -> "onUseSkill"
  | Ev_on_before_play_card -> "onBeforePlayCard"
  | Ev_on_play_card -> "onPlayCard"
  | Ev_on_declare_end -> "onDeclareEnd"
  | Ev_on_switch_active -> "onSwitchActive"
  | Ev_on_hand_card_inserted -> "onHandCardInserted"
  | Ev_on_reaction -> "onReaction"
  | Ev_on_generate_dice -> "onGenerateDice"
  | Ev_on_change_variable -> "onChangeVariable"
  | Ev_on_select_card -> "onSelectCard"
  | Ev_on_select_option -> "onSelectOption"
  | Ev_on_adventure -> "onAdventure"
  | Ev_on_damage_or_heal -> "onDamageOrHeal"
  | Ev_on_enter -> "onEnter"
  | Ev_on_dispose -> "onDispose"
  | Ev_on_revive -> "onRevive"
  | Ev_on_custom_event -> "onCustomEvent"

let inline_event_name_to_string = function
  | Ev_on_custom_event_inline -> "onCustomEventInline"
  | Ev_modify_damage_0 -> "modifyDamage0"
  | Ev_modify_damage_1 -> "modifyDamage1"
  | Ev_modify_damage_2 -> "modifyDamage2"
  | Ev_modify_damage_3 -> "modifyDamage3"
  | Ev_modify_heal_0 -> "modifyHeal0"
  | Ev_modify_heal_1 -> "modifyHeal1"
  | Ev_modify_change_variable -> "modifyChangeVariable"
  | Ev_modify_reaction -> "modifyReaction"
  | Ev_modify_zero_health -> "modifyZeroHealth"

let event_name_to_string = function
  | Trigger_initiative -> "initiative"
  | Trigger_inline e -> inline_event_name_to_string e
  | Trigger_queued e -> queued_event_name_to_string e

type insert_pile_strategy =
  | Pile_top
  | Pile_bottom
  | Pile_random
  | Pile_space_around
  | Pile_top_range of int
  | Pile_top_index of int

type create_entity_options = {
  modify_overridden_variables_only : bool;
  override_variables : variables option;
}

let default_create_entity_options =
  { modify_overridden_variables_only = false; override_variables = None }

type insert_entity_options = {
  create_opts : create_entity_options;
  move_reason : move_entity_reason option;
}

let default_insert_entity_options =
  { create_opts = default_create_entity_options; move_reason = None }

type iterator_state = { random : int; id : int } [@@deriving show, eq]

type character_definition = {
  id : int;
  version : Version.version_info;
  tags : Tags.character_tag list;
  var_configs : Tags.variable_config StrMap.t;
  skills : skill_definition list;
  associated_nightsouls_blessing : entity_definition option;
  enabled_lunar_reactions : Lunar_reaction.t list;
  special_energy : special_energy_config option;
}

and entity_definition = {
  id : int;
  entity_type : Tags.entity_type;
  version : Version.version_info;
  obtainable : bool;
  visible_var_name : string option;
  tags : Tags.entity_tag list;
  hint_text : string option;
  disable_tuning : bool;
  var_configs : Tags.variable_config StrMap.t;
  dispose_when_usage_is_zero : bool;
  dispose_on_master_defeated : bool;
  conflict_with : conflict_with_config option;
  skills : skill_definition list;
  description_dictionary : (string * (game_state -> int -> string)) list;
}

and attachment_definition = {
  id : int;
  version : Version.version_info;
  tags : Tags.entity_tag list;
  visible_var_name : string option;
  var_configs : Tags.variable_config StrMap.t;
  description_dictionary : (string * (game_state -> int -> string)) list;
  skills : skill_definition list;
  modifications : game_state -> int -> attachment_modification list;
}

and extension_definition = {
  id : int;
  version : Version.version_info;
  description : string;
  initial_state : Yojson.Safe.t;
  skills : skill_definition list;
}

and initiative_skill_config = {
  required_cost : Dice_req.t;
  computed_cost_size : int;
  computed_dice_cost_size : int;
  get_target : ops_handle -> skill_info -> initiative_skill_arg list;
  gain_energy : bool;
  should_fast : bool;
  always_charged : bool;
  always_plunging : bool;
  hidden : bool;
  omit_events : bool;
}

and skill_definition = {
  id : int;
  owner_type : owner_type;
  skill_type : skill_type option;
  trigger_on : event_name;
  initiative_config : initiative_skill_config option;
  usage_per_round_var_name : string option;
  action : ops_handle -> skill_info -> event_arg -> unit;
  filter : ops_handle -> skill_info -> event_arg -> bool;
}

and skill_info = {
  caller : any_state;
  definition : skill_definition;
  request_by : skill_info option;
}

and initiative_skill_arg = { targets : any_state list }

and character_state = {
  id : int;
  definition : character_definition;
  entities : entity_state list;
  variables : variables;
}

and entity_state = {
  id : int;
  definition : entity_definition;
  entry_status : entry_status;
  variables : variables;
  attachments : attachment_state list;
}

and attachment_state = {
  id : int;
  definition : attachment_definition;
  variables : variables;
}

and any_state =
  | St_character of character_state
  | St_entity of entity_state
  | St_attachment of attachment_state

and extension_state = {
  definition : extension_definition;
  state : Yojson.Safe.t;
}

and game_data = {
  extensions : extension_definition IntMap.t;
  characters : character_definition IntMap.t;
  entities : entity_definition IntMap.t;
  attachments : attachment_definition IntMap.t;
}

and player_state = {
  who : Player_id.t;
  initial_pile : entity_definition list;
  pile : entity_state list;
  active_character_id : int;
  hands : entity_state list;
  characters : character_state list;
  combat_statuses : entity_state list;
  supports : entity_state list;
  summons : entity_state list;
  dice : Dice_type.t list;
  declared_end : bool;
  has_defeated : bool;
  can_charged : bool;
  legend_used : bool;
  skip_next_turn : bool;
  defeated_switching : bool;
  plunging_status : plunging_status;
  round_skill_log : int list IntMap.t;
  phase_damage_log : damage_event_arg list;
  phase_reaction_log : reaction_event_arg list;
  removed_entities : any_state list;
}

and game_state = {
  data : game_data;
  config : game_config;
  version_behavior : version_behavior;
  iterators : iterator_state;
  phase : phase_type;
  prev_phase : phase_type option;
  round_number : int;
  current_turn : Player_id.t;
  winner : Player_id.t option;
  players : player_state * player_state;
  extensions : extension_state list;
}

and damage_info = {
  dmg_type : Damage_type.t;
  value : int;
  source : any_state;
  via : skill_info;
  target : character_state;
  target_aura : Aura.t;
  from_reaction : Reaction.t option;
  enabled_lunar_reactions : Lunar_reaction.t list;
}

and recorded_damage = {
  damage : damage_info;
  reaction : Reaction.t option;
  new_health : int;
  new_aura : Aura.t;
  is_skill_main_damage : bool;
  log : string;
}

and recorded_damage_set = {
  damages : recorded_damage list;
  total_value : int;
  cause_defeated : bool;
}

and heal_info = {
  heal_id : int;
  cancelled : bool;
  expected_value : int;
  value : int;
  heal_kind : heal_kind;
  source : any_state;
  via : skill_info;
  target : character_state;
  log : string;
}

and reaction_info = {
  reaction_type : Reaction.t;
  via : skill_info;
  target : character_state;
  from_damage : damage_info option;
}

and use_skill_info = {
  who : Player_id.t;
  skill : skill_info;
  targets : any_state list;
  main_damage_target_id : int option;
}

and play_card_info = {
  who : Player_id.t;
  skill : skill_info;
  targets : any_state list;
  will_be_effectless : bool;
}

and switch_active_info = {
  who : Player_id.t;
  from_char : character_state option;
  via : skill_info option;
  to_char : character_state;
  from_reaction : bool;
  fast : bool option;
}

and elemental_tuning_info = {
  who : Player_id.t;
  card : entity_state;
  result : Dice_type.t;
  allow_tuning_any_dice : bool;
}

and declare_end_info = { who : Player_id.t }

and action_info_base =
  | Act_use_skill of use_skill_info
  | Act_play_card of play_card_info
  | Act_switch_active of switch_active_info
  | Act_elemental_tuning of elemental_tuning_info
  | Act_declare_end of declare_end_info

and action_info = {
  base : action_info_base;
  original_cost : Dice_req.t;
  cost : Dice_req.t;
  original_fast : bool;
  fast : bool;
  validity : Action_validity.t;
  auto_selected_dice : Dice_type.t list;
  log : string;
  preview : Proto.Preview.PreviewData.t list;
}

and enter_event_info = { new_state : any_state; overridden : any_state option }

and variable_change_info = {
  var_name : string;
  old_value : int;
  new_value : int;
  diff_value : int;
  direction : modify_direction;
  mutable cancelled : bool;
}

and damage_event_arg = {
  dmg_on_time_state : game_state;
  dmg_target : character_state;
  dmg_target_who : Player_id.t;
  dmg_record : recorded_damage_set;
  dmg_total_value : int;
  dmg_reactions : Reaction.t list;
  dmg_cause_defeated : bool;
  dmg_types : Damage_type.t list;
}

and reaction_event_arg = {
  rx_on_time_state : game_state;
  rx_info : reaction_info;
  rx_via_who : Player_id.t;
  rx_target_who : Player_id.t;
}

and modify_roll_arg = {
  mr_on_time_state : game_state;
  mr_who : Player_id.t;
  mutable mr_fixed_dice : Dice_type.t list;
  mutable mr_extra_reroll_count : int;
  mutable mr_log : string;
}

and modify_action_arg = {
  ma_on_time_state : game_state;
  ma_base : action_info;
  mutable ma_cost : Dice_req.t;
  mutable ma_fast : bool;
  mutable ma_log : string;
}

and modify_damage_arg = {
  md_on_time_state : game_state;
  md_base : damage_info;
  mutable md_new_damage_type : Damage_type.t option;
  mutable md_increased : int;
  mutable md_multiplied : int option;
  mutable md_divider : int;
  mutable md_decreased : int;
  mutable md_log : string;
}

and modify_heal_arg = {
  mh_on_time_state : game_state;
  mh_base : heal_info;
  mutable mh_cancelled : bool;
  mutable mh_increased : int;
  mutable mh_decreased : int;
  mutable mh_log : string;
}

and modify_reaction_arg = {
  mrx_on_time_state : game_state;
  mrx_info : reaction_info;
  mrx_where : Query_ast.who_spec;
  mrx_here : Query_ast.who_spec;
  mutable mrx_cancel_apply_aura : bool;
  mutable mrx_cancel_core_effects : bool;
}

and zero_health_arg = {
  zh_on_time_state : game_state;
  zh_target : character_state;
  mutable zh_immune_by : skill_info option;
}

and event_arg =
  | Arg_plain of game_state
  | Arg_player of { on_time_state : game_state; who : Player_id.t }
  | Arg_initiative of initiative_skill_arg
  | Arg_modify_roll of modify_roll_arg
  | Arg_action of { on_time_state : game_state; action : action_info }
  | Arg_modify_action of modify_action_arg
  | Arg_use_skill of {
      on_time_state : game_state;
      caller_area : entity_area;
      skill : skill_info;
    }
  | Arg_play_card of { on_time_state : game_state; action : action_info }
  | Arg_switch_active of {
      on_time_state : game_state;
      info : switch_active_info;
    }
  | Arg_hand_card_inserted of {
      on_time_state : game_state;
      who : Player_id.t;
      card : entity_state;
      from_drawn : bool;
      overflowed : bool;
    }
  | Arg_reaction of reaction_event_arg
  | Arg_modify_reaction of modify_reaction_arg
  | Arg_generate_dice of {
      on_time_state : game_state;
      who : Player_id.t;
      dice : Dice_type.t list;
    }
  | Arg_change_variable of {
      on_time_state : game_state;
      entity : any_state;
      info : variable_change_info;
    }
  | Arg_select_card of {
      on_time_state : game_state;
      who : Player_id.t;
      selected : entity_definition;
    }
  | Arg_select_option of {
      on_time_state : game_state;
      who : Player_id.t;
      prompt : string;
      options : Proto.Rpc.SelectOption.t list;
      selected_index : int;
    }
  | Arg_damage of damage_event_arg
  | Arg_heal of { on_time_state : game_state; info : heal_info }
  | Arg_modify_damage of modify_damage_arg
  | Arg_modify_heal of modify_heal_arg
  | Arg_modify_zero_health of zero_health_arg
  | Arg_enter of { on_time_state : game_state; info : enter_event_info }
  | Arg_dispose of {
      on_time_state : game_state;
      entity : any_state;
      reason : remove_entity_reason;
      from : entity_area;
      via : skill_info option;
    }
  | Arg_revive of { on_time_state : game_state; target : character_state }
  | Arg_custom of {
      on_time_state : game_state;
      event : Tags.custom_event;
      payload : string;
    }

and mutation =
  | Step_random of { mutable out_value : int }
  | Step_id of { mutable out_value : int }
  | Change_phase of { new_phase : phase_type; mutable out_has_change : bool }
  | Step_round
  | Switch_turn
  | Set_winner of Player_id.t
  | Switch_active of { who : Player_id.t; value : character_state }
  | Swap_character_position of {
      who : Player_id.t;
      c0 : character_state;
      c1 : character_state;
    }
  | Create_character of { who : Player_id.t; mutable value : character_state }
  | Create_entity of {
      target : entity_area;
      target_index : int option;
      mutable value : entity_state;
    }
  | Create_attachment of {
      target : entity_area;
      mutable value : attachment_state;
    }
  | Move_entity of {
      value : entity_state;
      from : entity_area;
      target : entity_area;
      target_index : int option;
      reason : move_entity_reason;
    }
  | Mark_entry_settled of entity_state
  | Remove_entity of {
      from : entity_area;
      old_state : any_state;
      reason : remove_entity_reason;
    }
  | Modify_entity_var of {
      mutable state : any_state;
      var_name : string;
      value : int;
      direction : modify_direction;
      mutable out_old_value : int;
    }
  | Transform_definition of {
      mutable state : any_state;
      new_def :
        [ `Character of character_definition | `Entity of entity_definition ];
    }
  | Reset_variables of {
      mutable state : any_state;
      scope : [ `All | `Usage_per_round ];
    }
  | Reset_dice of {
      who : Player_id.t;
      value : Dice_type.t list;
      reason : reset_dice_reason;
      conversion_target_hint : Dice_type.t option;
    }
  | Set_plunging_status of { who : Player_id.t; value : plunging_status }
  | Set_player_flag of {
      who : Player_id.t;
      flag_name : player_flag;
      value : bool;
    }
  | Mutate_extension_state of { extension_id : int; new_state : Yojson.Safe.t }
  | Push_round_skill_log of { caller : character_state; skill_id : int }
  | Remove_round_skill_log of character_state
  | Clear_round_logs
  | Clear_removed_entities
  | Push_phase_damage_log of damage_event_arg
  | Push_phase_reaction_log of reaction_event_arg
  | Clear_phase_logs

and select_card_info =
  | Select_create_hand_card of entity_definition list
  | Select_create_entity of entity_definition list
  | Select_play_card of {
      cards : entity_definition list;
      target : play_card_target;
    }

and play_card_target =
  | Target_explicit of any_state list
  | Target_skip_if_required
  | Target_first
  | Target_random

and request_payload =
  | Req_switch_hands of { via : skill_info; who : Player_id.t }
  | Req_select_card of {
      via : skill_info;
      who : Player_id.t;
      info : select_card_info;
    }
  | Req_select_option of {
      via : skill_info;
      who : Player_id.t;
      prompt : string;
      options : Proto.Rpc.SelectOption.t list;
    }
  | Req_adventure of { via : skill_info; who : Player_id.t }
  | Req_reroll of { via : skill_info; who : Player_id.t; times : int }
  | Req_use_skill of {
      request_by : skill_info;
      who : Player_id.t;
      requesting_skill_id : int;
    }
  | Req_play_card of {
      request_by : skill_info;
      who : Player_id.t;
      card : entity_state;
      target : play_card_target;
      via_select : bool;
    }
  | Req_trigger_end_phase_skill of {
      request_by : skill_info;
      who : Player_id.t;
      requested_entity : any_state;
    }

and queued_event_or_request =
  | Queued_event of queued_event_name * event_arg
  | Queued_request of request_payload

and inline_event = inline_event_name * event_arg

and entity_or_def =
  | Existing_entity of entity_state
  | Fresh_entity_def of entity_definition

and insert_pile_payload =
  | Insert_new_card of { def : entity_definition; opts : create_entity_options }
  | Insert_move_card of {
      card : entity_state;
      from : entity_area;
      reason : move_entity_reason;
    }

and apply_aura_options = {
  from_damage : damage_info option;
  via : skill_info;
  enabled_lunar_reactions : Lunar_reaction.t list;
}

and ops_handle = {
  get_state : unit -> game_state;
  get_mode : unit -> Log.resolution_mode;
  get_entity_area : int -> entity_area;
  mutate : mutation -> mutation;
  log : Log.detail_log_type -> string -> unit;
  damage : damage_info -> unit;
  apply : character_state -> Damage_type.t -> apply_aura_options -> unit;
  heal : int -> character_state -> via:skill_info -> kind:heal_kind -> unit;
  set_variable : any_state -> variable_change_info -> skill_info -> unit;
  dispose :
    any_state ->
    ?reason:remove_entity_reason ->
    ?direct:bool ->
    via:skill_info ->
    unit ->
    unit;
  insert_entity_on_stage :
    entity_or_def ->
    entity_area ->
    skill_info ->
    insert_entity_options ->
    entity_state option * entity_state option;
  create_attachment :
    entity_state ->
    attachment_definition ->
    create_entity_options ->
    attachment_state option;
  create_hand_card :
    Player_id.t ->
    entity_definition ->
    ?for_immediate_play:bool ->
    create_entity_options ->
    entity_state option;
  draw_cards : Player_id.t -> int -> entity_state list;
  insert_pile_cards :
    insert_pile_payload list -> insert_pile_strategy -> Player_id.t -> unit;
  switch_active :
    Player_id.t ->
    character_state ->
    ?via:skill_info ->
    ?from_reaction:bool ->
    ?fast:bool option ->
    unit ->
    unit;
  generate_dice : Player_id.t -> Dice_type.t list -> unit;
  convert_dice : Player_id.t -> Dice_type.t -> [ `Count of int | `All ] -> unit;
  absorb_dice : Player_id.t -> [ `Seq | `Diff ] -> int -> Dice_type.t list;
  swap_character_position :
    Player_id.t -> character_state -> character_state -> unit;
  transform_definition :
    any_state ->
    [ `Character of character_definition | `Entity of entity_definition ] ->
    unit;
  mutate_extension_state : int -> Yojson.Safe.t -> unit;
  enqueue : queued_event_or_request -> unit;
  dispatch_inline : inline_event -> unit;
  run_inline_skill : any_state -> skill_definition -> event_arg -> unit;
  event_boundary : unit -> unit;
  random_int : int -> int;
  random_dice : int -> bool -> Dice_type.t list;
  shuffle_list : 'a. 'a list -> 'a list;
  random_subset_list : 'a. 'a list -> int -> 'a list;
}

let get_player (state : game_state) (who : Player_id.t) : player_state =
  match who with P0 -> fst state.players | P1 -> snd state.players

let with_player (state : game_state) (who : Player_id.t) (p : player_state) :
    game_state =
  let players =
    match who with P0 -> (p, snd state.players) | P1 -> (fst state.players, p)
  in
  { state with players }

let any_id = function
  | St_character c -> c.id
  | St_entity e -> e.id
  | St_attachment a -> a.id

let any_def_id = function
  | St_character c -> c.definition.id
  | St_entity e -> e.definition.id
  | St_attachment a -> a.definition.id

let any_type = function
  | St_character _ -> Tags.Character
  | St_entity e -> Tags.Entity e.definition.entity_type
  | St_attachment _ -> Tags.Attachment

let any_variables = function
  | St_character c -> c.variables
  | St_entity e -> e.variables
  | St_attachment a -> a.variables

let any_tags = function
  | St_character c ->
      List.map Tags.character_tag_to_entity_tag c.definition.tags
  | St_entity e -> e.definition.tags
  | St_attachment a -> a.definition.tags

let any_skills = function
  | St_character c -> c.definition.skills
  | St_entity e -> e.definition.skills
  | St_attachment a -> a.definition.skills

let any_var_configs = function
  | St_character c -> c.definition.var_configs
  | St_entity e -> e.definition.var_configs
  | St_attachment a -> a.definition.var_configs

let get_var_opt name st = StrMap.find_opt name (any_variables st)
let get_var_or_zero name st = Option.value ~default:0 (get_var_opt name st)

let stringify_state (st : any_state) : string =
  Printf.sprintf "[%s:%d](%d)"
    (Tags.any_entity_type_to_string (any_type st))
    (any_def_id st) (any_id st)

(* Exact Damage/Heal/Action modifier formulas *)

let eval_damage_info (arg : modify_damage_arg) : damage_info =
  let base = arg.md_base in
  let dmg_type = Option.value ~default:base.dmg_type arg.md_new_damage_type in
  let v1 = float_of_int (base.value + arg.md_increased) in
  let mul =
    float_of_int (Option.value ~default:1 arg.md_multiplied)
    /. float_of_int arg.md_divider
  in
  let v2 = int_of_float (Float.ceil (v1 *. mul)) in
  let value = max 0 (v2 - arg.md_decreased) in
  { base with dmg_type; value }

let eval_heal_info (arg : modify_heal_arg) : heal_info =
  let base = arg.mh_base in
  let expected =
    max 0
      (int_of_float
         (Float.ceil
            (float_of_int
               (base.expected_value + arg.mh_increased - arg.mh_decreased))))
  in
  let target_loss =
    get_var_or_zero "maxHealth" (St_character base.target)
    - get_var_or_zero "health" (St_character base.target)
  in
  let value = min expected target_loss in
  {
    base with
    cancelled = arg.mh_cancelled;
    expected_value = expected;
    value;
    log = arg.mh_log;
  }

let eval_action_info (arg : modify_action_arg) : action_info =
  {
    arg.ma_base with
    cost = Dice_req.normalize arg.ma_cost;
    fast = arg.ma_fast;
    log = arg.ma_log;
  }

let modify_action_priority : Dice_req_type.t list =
  [ Aligned; Cryo; Hydro; Pyro; Electro; Anemo; Geo; Dendro; Void ]
