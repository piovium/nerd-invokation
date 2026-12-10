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

module Core_reaction = Reaction
open Nerd_typings.Common_enums
open Core_types
module IntSet = CCSet.Make (Int)
module PlayerSet = CCSet.Make (Player_id)

type t = {
  mutator : State_mutator.t;
  mode : Log.resolution_mode;
  make_ops : t -> ops_handle;
  mutable pending_events : queued_event_or_request list;
  mutable pending_damage_targets : int list;
  mutable damage_by_target : recorded_damage_set IntMap.t;
  mutable events_to_resolve : queued_event_or_request list;
  mutable cause_defeated : bool;
  mutable has_main_damage : bool;
}

let create ~mutator ~mode ~make_ops : t =
  {
    mutator;
    mode;
    make_ops;
    pending_events = [];
    pending_damage_targets = [];
    damage_by_target = IntMap.empty;
    events_to_resolve = [];
    cause_defeated = false;
    has_main_damage = false;
  }

let enqueue (b : t) (ev : queued_event_or_request) =
  b.pending_events <- b.pending_events @ [ ev ]

let run_inline_skill (b : t) (caller : any_state) (sk : skill_definition)
    (arg : event_arg) =
  let ops = b.make_ops b in
  let info = { caller; definition = sk; request_by = None } in
  if sk.filter ops info arg then
    State_mutator.with_sub_log b.mutator Log.Skill
      (Printf.sprintf "Using inline skill [skill:%d]" sk.id) (fun () ->
        sk.action ops info arg)

let dispatch_inline (b : t) ((ev_name, arg) : inline_event) =
  let skills = Core_utils.all_skills b.mutator.state (Trigger_inline ev_name) in
  List.iter (fun (caller, sk) -> run_inline_skill b caller sk arg) skills

let record_damage (b : t) (dmg : damage_info) (log : string) : recorded_damage =
  let old_health = get_var_or_zero "health" (St_character dmg.target) in
  let new_health = max 0 (old_health - dmg.value) in
  let new_aura, reaction =
    Core_reaction.get_reaction ~damage_type:dmg.dmg_type
      ~target_aura:dmg.target_aura
      ~enabled_lunar_reactions:dmg.enabled_lunar_reactions
  in
  let is_skill_main_damage =
    if
      (not b.has_main_damage)
      && Core_utils.is_character_initiative_skill ~allow_technique:true dmg.via
      && Option.is_none dmg.from_reaction
      && dmg.dmg_type <> Piercing
    then (
      b.has_main_damage <- true;
      true)
    else false
  in
  let rec_dmg =
    { damage = dmg; reaction; new_health; new_aura; is_skill_main_damage; log }
  in
  let tid = dmg.target.id in
  let prev =
    Option.value
      ~default:{ damages = []; total_value = 0; cause_defeated = false }
      (IntMap.find_opt tid b.damage_by_target)
  in
  let died_now = old_health > 0 && new_health = 0 in
  let updated =
    {
      damages = prev.damages @ [ rec_dmg ];
      total_value = prev.total_value + dmg.value;
      cause_defeated = prev.cause_defeated || died_now;
    }
  in
  b.damage_by_target <- IntMap.add tid updated b.damage_by_target;
  if not (List.mem tid b.pending_damage_targets) then
    b.pending_damage_targets <- b.pending_damage_targets @ [ tid ];
  rec_dmg

let defeat_character (b : t) (ch_id : int) (failed_players : PlayerSet.t ref) =
  let who = area_who (State_mutator.get_entity_area b.mutator ch_id) in
  let ch =
    match Core_utils.get_entity_by_id b.mutator.state ch_id with
    | St_character c -> c
    | _ -> raise (Error.Core_internal_error "Expected character in defeat")
  in
  if get_var_or_zero "alive" (St_character ch) = 0 then ()
  else
    State_mutator.with_sub_log b.mutator Log.Primitive
      (Printf.sprintf "Character %s defeated"
         (stringify_state (St_character ch)))
      (fun () ->
        ignore
          (State_mutator.mutate b.mutator
             (Modify_entity_var
                {
                  state = St_character ch;
                  var_name = "alive";
                  value = 0;
                  direction = Dir_decrease;
                  out_old_value = 0;
                }));
        let energy_var =
          match ch.definition.special_energy with
          | Some se -> se.variable_name
          | None -> "energy"
        in
        let latest_ch = Core_utils.get_entity_by_id b.mutator.state ch_id in
        ignore
          (State_mutator.mutate b.mutator
             (Modify_entity_var
                {
                  state = latest_ch;
                  var_name = energy_var;
                  value = 0;
                  direction = Dir_decrease;
                  out_old_value = 0;
                }));
        let latest_ch2 = Core_utils.get_entity_by_id b.mutator.state ch_id in
        ignore
          (State_mutator.mutate b.mutator
             (Modify_entity_var
                {
                  state = latest_ch2;
                  var_name = "aura";
                  value = Aura.to_int Aura.None;
                  direction = Dir_none;
                  out_old_value = 0;
                }));
        ignore
          (State_mutator.mutate b.mutator
             (Set_player_flag
                { who; flag_name = Flag_has_defeated; value = true }));
        let latest_ch3 =
          match Core_utils.get_entity_by_id b.mutator.state ch_id with
          | St_character c -> c
          | _ -> assert false
        in
        ignore
          (State_mutator.mutate b.mutator (Remove_round_skill_log latest_ch3));
        let p = get_player b.mutator.state who in
        let any_alive =
          List.exists
            (fun (c : character_state) ->
              get_var_or_zero "alive" (St_character c) = 1)
            p.characters
        in
        if not any_alive then
          failed_players := PlayerSet.add who !failed_players)

let collect_hci_events (b : t) =
  let cfg = b.mutator.state.config in
  let first_who = if cfg.host_related_execution then cfg.host_who else P0 in
  let player_order = [ first_who; Player_id.flip first_who ] in
  List.iter
    (fun is_removed ->
      List.iter
        (fun who ->
          let p = get_player b.mutator.state who in
          let items =
            if is_removed then p.removed_entities
            else List.map (fun e -> St_entity e) p.hands
          in
          List.iter
            (fun st ->
              match st with
              | St_entity card when card.entry_status <> Settled ->
                  let from_drawn = card.entry_status = Pending_from_drawn in
                  enqueue b
                    (Queued_event
                       ( Ev_on_hand_card_inserted,
                         Arg_hand_card_inserted
                           {
                             on_time_state = b.mutator.state;
                             who;
                             card;
                             from_drawn;
                             overflowed = is_removed;
                           } ));
                  ignore
                    (State_mutator.mutate b.mutator (Mark_entry_settled card))
              | _ -> ())
            items)
        player_order)
    [ false; true ]

let settle_boundary (b : t) =
  let safe_damage_events = ref [] in
  let critical_damage_events = ref [] in
  let failed_players = ref PlayerSet.empty in
  List.iter
    (fun target_id ->
      let dmg_rec = IntMap.find target_id b.damage_by_target in
      let target =
        match Core_utils.get_entity_by_id b.mutator.state target_id with
        | St_character c -> c
        | _ -> assert false
      in
      let final_rec =
        if dmg_rec.cause_defeated then (
          let zh_arg =
            {
              zh_on_time_state = b.mutator.state;
              zh_target = target;
              zh_immune_by = None;
            }
          in
          dispatch_inline b
            (Ev_modify_zero_health, Arg_modify_zero_health zh_arg);
          match zh_arg.zh_immune_by with
          | None ->
              defeat_character b target.id failed_players;
              b.cause_defeated <- true;
              dmg_rec
          | Some _ ->
              let updated = { dmg_rec with cause_defeated = false } in
              b.damage_by_target <-
                IntMap.add target_id updated b.damage_by_target;
              updated)
        else dmg_rec
      in
      let target_latest =
        match Core_utils.get_entity_by_id b.mutator.state target_id with
        | St_character c -> c
        | _ -> assert false
      in
      let target_who =
        area_who (State_mutator.get_entity_area b.mutator target_id)
      in
      let reactions =
        List.filter_map
          (fun (d : recorded_damage) -> d.reaction)
          final_rec.damages
      in
      let dmg_types =
        List.map
          (fun (d : recorded_damage) -> d.damage.dmg_type)
          final_rec.damages
      in
      let de =
        {
          dmg_on_time_state = b.mutator.state;
          dmg_target = target_latest;
          dmg_target_who = target_who;
          dmg_record = final_rec;
          dmg_total_value = final_rec.total_value;
          dmg_reactions = reactions;
          dmg_cause_defeated = final_rec.cause_defeated;
          dmg_types;
        }
      in
      let ev = Queued_event (Ev_on_damage_or_heal, Arg_damage de) in
      if final_rec.cause_defeated then
        critical_damage_events := !critical_damage_events @ [ ev ]
      else safe_damage_events := !safe_damage_events @ [ ev ];
      ignore (State_mutator.mutate b.mutator (Push_phase_damage_log de)))
    b.pending_damage_targets;
  collect_hci_events b;
  if not (PlayerSet.is_empty !failed_players) then (
    let winner_opt =
      if PlayerSet.cardinal !failed_players = 1 then
        Some (Player_id.flip (PlayerSet.choose !failed_players))
      else None
    in
    ignore
      (State_mutator.mutate b.mutator
         (Change_phase { new_phase = Game_end; out_has_change = false }));
    match winner_opt with
    | Some w -> ignore (State_mutator.mutate b.mutator (Set_winner w))
    | None -> ());
  b.events_to_resolve <-
    b.events_to_resolve @ b.pending_events @ !safe_damage_events
    @ !critical_damage_events;
  b.pending_events <- [];
  b.pending_damage_targets <- []

let finish_events (b : t) : queued_event_or_request list * bool =
  settle_boundary b;
  (b.events_to_resolve, b.cause_defeated)
