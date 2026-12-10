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
open Core_types

let expose_phase_type : phase_type -> Proto.State.PhaseType.t = function
  | Init_hands -> PHASE_TYPE_INIT_HANDS
  | Init_actives -> PHASE_TYPE_INIT_ACTIVES
  | Roll -> PHASE_TYPE_ROLL
  | Action -> PHASE_TYPE_ACTION
  | End -> PHASE_TYPE_END
  | Game_end -> PHASE_TYPE_GAME_END

let expose_entity_where : entity_area -> Proto.Mutation.EntityArea.t = function
  | Area_characters _ -> ENTITY_AREA_CHARACTER
  | Area_combat_statuses _ -> ENTITY_AREA_COMBAT_STATUS
  | Area_summons _ -> ENTITY_AREA_SUMMON
  | Area_supports _ -> ENTITY_AREA_SUPPORT
  | Area_hands _ -> ENTITY_AREA_HAND
  | Area_pile _ -> ENTITY_AREA_PILE
  | Area_removed_entities _ -> ENTITY_AREA_UNSPECIFIED

let expose_entity_type : Tags.entity_type -> Proto.State.EntityType.t = function
  | Event_card -> ENTITY_TYPE_EVENT_CARD
  | Status -> ENTITY_TYPE_STATUS
  | Combat_status -> ENTITY_TYPE_COMBAT_STATUS
  | Summon -> ENTITY_TYPE_SUMMON
  | Support -> ENTITY_TYPE_SUPPORT
  | Equipment -> ENTITY_TYPE_EQUIPMENT

let expose_move_reason : move_entity_reason -> Proto.Mutation.MoveEntityReason.t
    = function
  | Move_switch -> MOVE_ENTITY_REASON_SWITCH
  | Move_draw -> MOVE_ENTITY_REASON_DRAW
  | Move_undraw -> MOVE_ENTITY_REASON_UNDRAW
  | Move_steal -> MOVE_ENTITY_REASON_STEAL
  | Move_swap -> MOVE_ENTITY_REASON_SWAP
  | Move_equip -> MOVE_ENTITY_REASON_EQUIP
  | Move_create_support -> MOVE_ENTITY_REASON_CREATE_SUPPORT
  | Move_unequip -> MOVE_ENTITY_REASON_UNEQUIP
  | Move_unsupport -> MOVE_ENTITY_REASON_UNSUPPORT
  | Move_unspecified -> MOVE_ENTITY_REASON_UNSPECIFIED

let expose_remove_reason :
    remove_entity_reason -> Proto.Mutation.RemoveEntityReason.t = function
  | Remove_discarded -> REMOVE_ENTITY_REASON_DISCARDED
  | Remove_target_of_support_played ->
      REMOVE_ENTITY_REASON_TARGET_OF_SUPPORT_PLAYED
  | Remove_elemental_tuning -> REMOVE_ENTITY_REASON_ELEMENTAL_TUNING
  | Remove_event_card_drawn -> REMOVE_ENTITY_REASON_EVENT_CARD_DRAWN
  | Remove_event_card_played -> REMOVE_ENTITY_REASON_EVENT_CARD_PLAYED
  | Remove_event_card_play_no_effect ->
      REMOVE_ENTITY_REASON_EVENT_CARD_PLAY_NO_EFFECT
  | Remove_equip_overridden -> REMOVE_ENTITY_REASON_EQUIP_OVERRIDDEN
  | Remove_equipment_replaced -> REMOVE_ENTITY_REASON_EQUIPMENT_REPLACED
  | Remove_overflow -> REMOVE_ENTITY_REASON_OVERFLOW
  | Remove_parent_moved -> REMOVE_ENTITY_REASON_PARENT_MOVED
  | Remove_cost_attachment_neutralized ->
      REMOVE_ENTITY_REASON_COST_ATTACHMENT_NEUTRALIZED
  | Remove_selected_card_not_played ->
      REMOVE_ENTITY_REASON_SELECTED_CARD_NOT_PLAYED
  | Remove_unspecified -> REMOVE_ENTITY_REASON_UNSPECIFIED

let expose_reset_dice_reason :
    reset_dice_reason -> Proto.Mutation.ResetDiceReason.t = function
  | Dice_roll -> RESET_DICE_REASON_ROLL
  | Dice_consume -> RESET_DICE_REASON_CONSUME
  | Dice_elemental_tuning -> RESET_DICE_REASON_ELEMENTAL_TUNING
  | Dice_generate -> RESET_DICE_REASON_GENERATE
  | Dice_convert -> RESET_DICE_REASON_CONVERT
  | Dice_absorb -> RESET_DICE_REASON_ABSORB
  | Dice_unspecified -> RESET_DICE_REASON_UNSPECIFIED

let expose_direction : modify_direction -> Proto.Mutation.ModifyDirection.t =
  function
  | Dir_increase -> MODIFY_DIRECTION_INCREASE
  | Dir_decrease -> MODIFY_DIRECTION_DECREASE
  | Dir_none -> MODIFY_DIRECTION_UNSPECIFIED

let expose_heal_kind : heal_kind option -> Proto.Mutation.HealKind.t = function
  | None -> HEAL_KIND_NOT_A_HEAL
  | Some Heal_common -> HEAL_KIND_COMMON
  | Some Heal_immune_defeated -> HEAL_KIND_IMMUNE_DEFEATED
  | Some Heal_revive -> HEAL_KIND_REVIVE
  | Some Heal_increase_max_health -> HEAL_KIND_INCREASE_MAX_HEALTH
  | Some Heal_distribution -> HEAL_KIND_DISTRIBUTION

let expose_attachment (state : game_state option) (att : attachment_state) :
    Proto.State.AttachmentState.t =
  let description_dictionary =
    match state with
    | None -> []
    | Some st ->
        List.map
          (fun (k, fn) -> (k, fn st att.id))
          att.definition.description_dictionary
  in
  let variable_value =
    Option.bind att.definition.visible_var_name (fun name ->
        StrMap.find_opt name att.variables)
  in
  Proto.State.AttachmentState.make ~id:att.id ~definition_id:att.definition.id
    ~description_dictionary ?variable_name:att.definition.visible_var_name
    ?variable_value ()

let expose_entity (state : game_state option) (e : entity_state) ~(hide : bool)
    : Proto.State.EntityState.t =
  let equipment : Proto.State.EquipmentType.t option =
    match e.definition.entity_type with
    | Tags.Equipment ->
        if List.mem Tags.Artifact e.definition.tags then
          Some EQUIPMENT_TYPE_ARTIFACT
        else if List.mem Tags.Weapon_equip e.definition.tags then
          Some EQUIPMENT_TYPE_WEAPON
        else if List.mem Tags.Technique e.definition.tags then
          Some EQUIPMENT_TYPE_TECHNIQUE
        else Some EQUIPMENT_TYPE_OTHER
    | _ -> None
  in
  let hide = hide || e.definition.id = 0 in
  let description_dictionary =
    if hide then []
    else
      match state with
      | None -> []
      | Some st ->
          List.map
            (fun (k, fn) -> (k, fn st e.id))
            e.definition.description_dictionary
  in
  let has_usage_per_round =
    List.exists
      (fun name ->
        Option.value ~default:0 (StrMap.find_opt name e.variables) <> 0)
      Tags.usage_per_round_variable_names
  in
  let definition_cost =
    if hide then []
    else
      let reqs = Dice_req.to_proto (Core_utils.cost_of_card e.definition) in
      match reqs with
      | [ ({ type' = DICE_REQUIREMENT_TYPE_LEGEND; _ } as single) ] ->
          [
            Proto.Enums.DiceRequirement.make
              ~type':DICE_REQUIREMENT_TYPE_ALIGNED ~count:0 ();
            single;
          ]
      | _ -> reqs
  in
  let all_tags =
    e.definition.tags
    @ List.concat_map
        (fun (a : attachment_state) -> a.definition.tags)
        e.attachments
  in
  let pb_tags =
    List.fold_left
      (fun acc t ->
        match t with
        | Tags.Abyss -> acc lor card_tag_abyss
        | Tags.Conductive -> acc lor card_tag_conductive
        | _ -> acc)
      0 all_tags
  in
  let variable_value =
    Option.bind e.definition.visible_var_name (fun name ->
        StrMap.find_opt name e.variables)
  in
  let hint_icon = StrMap.find_opt "hintIcon" e.variables in
  let attachment =
    if hide then [] else List.map (expose_attachment state) e.attachments
  in
  Proto.State.EntityState.make ~id:e.id
    ~type':
      (if hide then ENTITY_TYPE_UNSPECIFIED
       else expose_entity_type e.definition.entity_type)
    ~definition_id:(if hide then 0 else e.definition.id)
    ?variable_value ?variable_name:e.definition.visible_var_name
    ~has_usage_per_round ?hint_icon ?hint_text:e.definition.hint_text ?equipment
    ~description_dictionary ~definition_cost ~tags:pb_tags ~attachment ()

let expose_character_tags (entities : entity_state list) : int =
  List.fold_left
    (fun acc (et : entity_state) ->
      List.fold_left
        (fun acc2 t ->
          match t with
          | Tags.Shield -> acc2 lor character_tag_shield
          | Tags.Barrier ->
              let b_usage =
                Option.value ~default:0
                  (StrMap.find_opt "barrierUsage" et.variables)
              in
              let usage =
                Option.value ~default:0 (StrMap.find_opt "usage" et.variables)
              in
              if b_usage <> 0 || usage <> 0 then acc2 lor character_tag_barrier
              else acc2
          | Tags.Disable_skill -> acc2 lor character_tag_disable_skill
          | Tags.Nightsouls_blessing ->
              acc2 lor character_tag_nightsouls_blessing
          | Tags.Bond_of_life -> acc2 lor character_tag_bond_of_life
          | _ -> acc2)
        acc et.definition.tags)
    0 entities

let expose_character (state : game_state option) (player : player_state option)
    (ch : character_state) : Proto.State.CharacterState.t =
  let extra_entities =
    match player with
    | Some p when p.active_character_id = ch.id -> p.combat_statuses @ p.summons
    | _ -> []
  in
  let tags = expose_character_tags (extra_entities @ ch.entities) in
  let energy, max_energy, special_energy_name =
    match ch.definition.special_energy with
    | None ->
        ( get_var_or_zero "energy" (St_character ch),
          get_var_or_zero "maxEnergy" (St_character ch),
          None )
    | Some se ->
        ( get_var_or_zero se.variable_name (St_character ch),
          se.slot_size,
          Some se.variable_name )
  in
  let aura =
    Aura.of_int (get_var_or_zero "aura" (St_character ch))
    |> Option.value ~default:Aura.None
    |> Aura.to_proto
  in
  Proto.State.CharacterState.make ~id:ch.id ~definition_id:ch.definition.id
    ~defeated:(get_var_or_zero "alive" (St_character ch) = 0)
    ~entity:(List.map (expose_entity state ~hide:false) ch.entities)
    ~health:(get_var_or_zero "health" (St_character ch))
    ~max_health:(get_var_or_zero "maxHealth" (St_character ch))
    ~energy ~max_energy ~aura ~tags ?special_energy_name ()

let expose_initiative_skill (sk : skill_definition) : Proto.State.SkillInfo.t =
  let cost =
    match sk.initiative_config with
    | Some cfg -> Dice_req.to_proto cfg.required_cost
    | None -> []
  in
  Proto.State.SkillInfo.make ~definition_id:sk.id ~definition_cost:cost ()

let expose_state (who : Player_id.t) (state : game_state) : Proto.State.State.t
    =
  let expose_player (p : player_state) =
    let is_self = Player_id.equal p.who who in
    let skills = Core_utils.initiative_skills_of_player p |> List.map snd in
    let dice =
      if is_self then List.map Dice_type.to_proto p.dice
      else List.map (fun _ -> Proto.Enums.DiceType.DICE_TYPE_UNSPECIFIED) p.dice
    in
    Proto.State.PlayerState.make ~active_character_id:p.active_character_id
      ~pile_card:(List.map (expose_entity (Some state) ~hide:true) p.pile)
      ~hand_card:
        (List.map (expose_entity (Some state) ~hide:(not is_self)) p.hands)
      ~character:
        (List.map (expose_character (Some state) (Some p)) p.characters)
      ~dice
      ~combat_status:
        (List.map (expose_entity (Some state) ~hide:false) p.combat_statuses)
      ~support:(List.map (expose_entity (Some state) ~hide:false) p.supports)
      ~summon:(List.map (expose_entity (Some state) ~hide:false) p.summons)
      ~initiative_skill:
        (if is_self then List.map expose_initiative_skill skills else [])
      ~declared_end:p.declared_end ~legend_used:p.legend_used
      ~status:PLAYER_STATUS_UNSPECIFIED ()
  in
  let p0, p1 = state.players in
  Proto.State.State.make
    ~phase:(expose_phase_type state.phase)
    ~current_turn:(Player_id.to_int state.current_turn)
    ~round_number:state.round_number
    ?winner:(Option.map Player_id.to_int state.winner)
    ~player:[ expose_player p0; expose_player p1 ]
    ()

let expose_mutation (who : Player_id.t) (m : mutation) :
    Proto.Mutation.ExposedMutation.t option =
  let wrap mut = Some (Proto.Mutation.ExposedMutation.make ~mutation:mut ()) in
  match m with
  | Step_random _ | Step_id _ | Mutate_extension_state _
  | Clear_removed_entities | Mark_entry_settled _ | Push_round_skill_log _
  | Remove_round_skill_log _ | Clear_round_logs | Push_phase_damage_log _
  | Push_phase_reaction_log _ | Clear_phase_logs | Set_plunging_status _
  | Switch_active _ ->
      None
  | Set_player_flag { who = w; flag_name; value } -> (
      let pb_flag =
        match flag_name with
        | Flag_declared_end ->
            Some Proto.Mutation.PlayerFlag.PLAYER_FLAG_DECLARED_END
        | Flag_legend_used -> Some PLAYER_FLAG_LEGEND_USED
        | _ -> None
      in
      match pb_flag with
      | None -> None
      | Some flag_name ->
          wrap
            (`Set_player_flag
               (Proto.Mutation.SetPlayerFlagEM.make ~who:(Player_id.to_int w)
                  ~flag_name ~flag_value:value ())))
  | Swap_character_position { who = w; c0; c1 } ->
      wrap
        (`Swap_character_position
           (Proto.Mutation.SwapCharacterPositionEM.make
              ~who:(Player_id.to_int w) ~character_0_id:c0.id
              ~character_0_definition_id:c0.definition.id ~character_1_id:c1.id
              ~character_1_definition_id:c1.definition.id ()))
  | Change_phase { new_phase; out_has_change } ->
      wrap
        (`Change_phase
           (Proto.Mutation.ChangePhaseEM.make ~has_change:out_has_change
              ~new_phase:(expose_phase_type new_phase)
              ()))
  | Step_round -> wrap (`Step_round (Proto.Mutation.StepRoundEM.make ()))
  | Switch_turn -> wrap (`Switch_turn (Proto.Mutation.SwitchTurnEM.make ()))
  | Set_winner w ->
      wrap
        (`Set_winner
           (Proto.Mutation.SetWinnerEM.make ~winner:(Player_id.to_int w) ()))
  | Create_character { who = w; value } ->
      wrap
        (`Create_character
           (Proto.Mutation.CreateCharacterEM.make ~who:(Player_id.to_int w)
              ~character:(expose_character None None value)
              ()))
  | Create_entity { target; value; _ } ->
      let t_who = area_who target in
      let hidden =
        (not (Player_id.equal t_who who))
        && match target with Area_hands _ -> true | _ -> false
      in
      let master_character_id =
        match target with
        | Area_characters { character_id; _ } -> Some character_id
        | _ -> None
      in
      wrap
        (`Create_entity
           (Proto.Mutation.CreateEntityEM.make ~who:(Player_id.to_int t_who)
              ~where:(expose_entity_where target)
              ~entity:(expose_entity None value ~hide:hidden)
              ?master_character_id ()))
  | Create_attachment { target; value } ->
      let t_who = area_who target in
      let master_card_id =
        match target with
        | Area_hands { card_id; _ } | Area_pile { card_id; _ } -> card_id
        | _ -> 0
      in
      wrap
        (`Create_attachment
           (Proto.Mutation.CreateAttachmentEM.make ~who:(Player_id.to_int t_who)
              ~where:(expose_entity_where target)
              ~attachment:(expose_attachment None value)
              ~master_card_id ()))
  | Move_entity { value; from; target; target_index; reason } ->
      let from_who = area_who from in
      let to_who = area_who target in
      let is_hidden_area =
        match target with Area_hands _ | Area_pile _ -> true | _ -> false
      in
      let hidden = (not (Player_id.equal from_who who)) && is_hidden_area in
      let to_master_character_id =
        match target with
        | Area_characters { character_id; _ } -> Some character_id
        | _ -> None
      in
      wrap
        (`Move_entity
           (Proto.Mutation.MoveEntityEM.make
              ~from_who:(Player_id.to_int from_who)
              ~from_where:(expose_entity_where from)
              ~to_who:(Player_id.to_int to_who)
              ~to_where:(expose_entity_where target)
              ?to_master_character_id ?target_index
              ~entity:(expose_entity None value ~hide:hidden)
              ~reason:(expose_move_reason reason)
              ()))
  | Remove_entity { from; old_state; reason } -> (
      match old_state with
      | St_character _ | St_attachment _ -> None
      | St_entity ent ->
          let f_who = area_who from in
          let in_hp =
            match from with Area_hands _ | Area_pile _ -> true | _ -> false
          in
          let hidden_reason =
            match reason with
            | Remove_overflow | Remove_elemental_tuning -> true
            | _ -> false
          in
          let hidden =
            (not (Player_id.equal f_who who)) && in_hp && hidden_reason
          in
          wrap
            (`Remove_entity
               (Proto.Mutation.RemoveEntityEM.make ~who:(Player_id.to_int f_who)
                  ~where:(expose_entity_where from)
                  ~entity:(expose_entity None ent ~hide:hidden)
                  ~reason:(expose_remove_reason reason)
                  ())))
  | Modify_entity_var mv ->
      let should_expose =
        match mv.state with
        | St_character _ -> true
        | St_entity e -> e.definition.visible_var_name = Some mv.var_name
        | St_attachment _ -> false
      in
      if not should_expose then None
      else
        wrap
          (`Modify_entity_var
             (Proto.Mutation.ModifyEntityVarEM.make ~entity_id:(any_id mv.state)
                ~entity_definition_id:(any_def_id mv.state)
                ~variable_name:mv.var_name ~variable_value:mv.value
                ~old_value:mv.out_old_value
                ~direction:(expose_direction mv.direction)
                ()))
  | Reset_variables rv ->
      if rv.scope <> `Usage_per_round then None
      else
        wrap
          (`Reset_variables
             (Proto.Mutation.ResetVariablesEM.make ~entity_id:(any_id rv.state)
                ~entity_definition_id:(any_def_id rv.state) ()))
  | Transform_definition td ->
      let new_id =
        match td.new_def with `Character d -> d.id | `Entity d -> d.id
      in
      wrap
        (`Transform_definition
           (Proto.Mutation.TransformDefinitionEM.make
              ~entity_id:(any_id td.state) ~new_entity_definition_id:new_id ()))
  | Reset_dice { who = w; value; reason; conversion_target_hint } ->
      let dice =
        if Player_id.equal w who then List.map Dice_type.to_proto value
        else
          List.map (fun _ -> Proto.Enums.DiceType.DICE_TYPE_UNSPECIFIED) value
      in
      wrap
        (`Reset_dice
           (Proto.Mutation.ResetDiceEM.make ~who:(Player_id.to_int w) ~dice
              ~reason:(expose_reset_dice_reason reason)
              ?conversion_target_hint:
                (Option.map Dice_type.to_proto conversion_target_hint)
              ()))

let expose_action (act : action_info) : Proto.Rpc.Action.t =
  let required_cost = Dice_req.to_proto act.cost in
  let auto_selected_dice = List.map Dice_type.to_proto act.auto_selected_dice in
  let validity = Action_validity.to_proto act.validity in
  let action =
    match act.base with
    | Act_use_skill u ->
        `Use_skill
          (Proto.Action.UseSkillAction.make
             ~skill_definition_id:u.skill.definition.id
             ~target_ids:(List.map any_id u.targets)
             ?main_damage_target_id:u.main_damage_target_id ())
    | Act_play_card c ->
        `Play_card
          (Proto.Action.PlayCardAction.make ~card_id:(any_id c.skill.caller)
             ~card_definition_id:(any_def_id c.skill.caller)
             ~target_ids:(List.map any_id c.targets)
             ~will_be_effectless:c.will_be_effectless ())
    | Act_switch_active s ->
        `Switch_active
          (Proto.Action.SwitchActiveAction.make ~character_id:s.to_char.id
             ~character_definition_id:s.to_char.definition.id ())
    | Act_elemental_tuning t ->
        `Elemental_tuning
          (Proto.Action.ElementalTuningAction.make ~removed_card_id:t.card.id
             ~target_dice:(Dice_type.to_proto t.result)
             ~allow_tuning_any_dice:t.allow_tuning_any_dice ())
    | Act_declare_end _ -> `Declare_end (Proto.Action.DeclareEndAction.make ())
  in
  Proto.Rpc.Action.make ~action ~required_cost ~auto_selected_dice ~validity
    ~preview:act.preview ~is_fast:act.fast ()

let verify_switch_hands_ids (ids : int list) : (unit, string) result =
  let module S = CCSet.Make (Int) in
  let unique = S.of_list ids in
  if S.cardinal unique <> List.length ids then
    Error "Invalid response of switchHands: duplicate card ids"
  else Ok ()
