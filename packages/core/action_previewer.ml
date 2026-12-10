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
module Proto = Nerd_typings.Proto
open Core_types

let with_preview_effects f =
  try f () with
  | effect Game_effects.Notify _, k -> Effect.Deep.continue k ()
  | effect Game_effects.Pause _, k -> Effect.Deep.continue k ()
  | effect Game_effects.Rpc _, k ->
      Effect.Deep.discontinue k Error.Io_not_provided

type preview_sim = {
  mutator : State_mutator.t;
  state_mutations : mutation list ref;
  exposed_mutations : Proto.Mutation.ExposedMutation.t list ref;
  aborted : bool ref;
  skip_error : bool;
}

let create_sim (initial_state : game_state) ~(skip_error : bool) : preview_sim =
  let state_mutations = ref [] in
  let exposed_mutations = ref [] in
  let logger = Log.create () in
  let mutator =
    State_mutator.create initial_state
      {
        logger = Some logger;
        on_notify =
          (fun notif ->
            state_mutations := !state_mutations @ notif.update.state_mutations;
            exposed_mutations := !exposed_mutations @ notif.exposed_mutations);
        on_pause = (fun _ -> ());
      }
  in
  {
    mutator;
    state_mutations;
    exposed_mutations;
    aborted = ref false;
    skip_error;
  }

let set_logger_env sim mode =
  match sim.mutator.callbacks.logger with
  | Some l -> l.environment <- mode
  | None -> ()

let precalculate_event sim ev =
  set_logger_env sim Log.Precalculate;
  with_preview_effects (fun () ->
      try Skill_resolver.resolve_events sim.mutator Log.Precalculate [ ev ] with
      | Error.Io_not_provided | Error.Preview_aborted _ -> ()
      | ex when sim.skip_error ->
          ignore ex;
          ())

let preview_event sim ev =
  if !(sim.aborted) then ()
  else (
    set_logger_env sim Log.Preview;
    with_preview_effects (fun () ->
        try Skill_resolver.resolve_events sim.mutator Log.Preview [ ev ] with
        | Error.Preview_aborted _ | Error.Io_not_provided -> sim.aborted := true
        | ex when sim.skip_error ->
            ignore ex;
            ()))

let preview_skill sim skill_info arg =
  if !(sim.aborted) then ()
  else (
    set_logger_env sim Log.Preview;
    with_preview_effects (fun () ->
        try
          Skill_resolver.resolve_skill sim.mutator Log.Preview skill_info arg
        with
        | Error.Preview_aborted _ | Error.Io_not_provided -> sim.aborted := true
        | ex when sim.skip_error ->
            ignore ex;
            ()))

let get_main_damage_target_id sim : int option =
  List.find_map
    (fun (em : Proto.Mutation.ExposedMutation.t) ->
      match em with
      | `Damage d when d.is_skill_main_damage -> Some d.target_id
      | _ -> None)
    !(sim.exposed_mutations)

let exposed_to_preview_data (em : Proto.Mutation.ExposedMutation.t) :
    Proto.Preview.PreviewData.t option =
  match em with
  | `Switch_active s -> Some (`Switch_active s)
  | `Create_entity c -> Some (`Create_entity c)
  | `Remove_entity r -> Some (`Remove_entity r)
  | `Modify_entity_var m -> Some (`Modify_entity_var m)
  | `Transform_definition t -> Some (`Transform_definition t)
  | `Damage d -> Some (`Damage d)
  | `Apply_aura a -> Some (`Apply_aura a)
  | `Move_entity mv -> Some (`Move_entity mv)
  | _ -> None

let get_preview_data sim : Proto.Preview.PreviewData.t list =
  let result = ref [] in
  let new_actives = ref IntMap.empty in
  List.iter
    (fun (em : Proto.Mutation.ExposedMutation.t) ->
      match em with
      | `Damage _ | `Apply_aura _ -> result := !result @ [ em ]
      | `Switch_active s -> new_actives := IntMap.add s.who em !new_actives
      | _ -> ())
    !(sim.exposed_mutations);
  let new_healths = ref IntMap.empty in
  let new_energies = ref IntMap.empty in
  let new_auras = ref IntMap.empty in
  let new_alives = ref IntMap.empty in
  let new_visible_vars = ref IntMap.empty in
  let record_var map_ref st var_name value direction old_value =
    let id = any_id st in
    let first_dir =
      match IntMap.find_opt id !map_ref with
      | Some (Modify_entity_var prev) -> prev.direction
      | _ -> direction
    in
    map_ref :=
      IntMap.add id
        (Modify_entity_var
           {
             state = st;
             var_name;
             value;
             direction = first_dir;
             out_old_value = old_value;
           })
        !map_ref
  in
  List.iter
    (fun mut ->
      match mut with
      | Modify_entity_var mv -> (
          match mv.state with
          | St_character ch -> (
              match mv.var_name with
              | "health" ->
                  record_var new_healths mv.state mv.var_name mv.value
                    mv.direction mv.out_old_value
              | "energy" ->
                  record_var new_energies mv.state mv.var_name mv.value
                    mv.direction mv.out_old_value
              | "aura" ->
                  record_var new_auras mv.state mv.var_name mv.value
                    mv.direction mv.out_old_value
              | "alive" ->
                  record_var new_alives mv.state mv.var_name mv.value
                    mv.direction mv.out_old_value
              | vn -> (
                  match ch.definition.special_energy with
                  | Some se when String.equal vn se.variable_name ->
                      record_var new_energies mv.state "energy" mv.value
                        mv.direction mv.out_old_value
                  | _ -> ()))
          | St_entity ent -> (
              match ent.definition.visible_var_name with
              | Some vn when String.equal vn mv.var_name ->
                  record_var new_visible_vars mv.state mv.var_name mv.value
                    mv.direction mv.out_old_value
              | _ -> ())
          | St_attachment _ -> ())
      | Create_entity _ | Move_entity _ | Remove_entity _ -> (
          match Io.expose_mutation P0 mut with
          | Some em -> result := !result @ [ em ]
          | None -> ())
      | _ -> ())
    !(sim.state_mutations);
  let active_ems = IntMap.bindings !new_actives |> List.map snd in
  let var_ems =
    [ !new_healths; !new_energies; !new_auras; !new_alives; !new_visible_vars ]
    |> List.concat_map (fun m -> IntMap.bindings m |> List.map snd)
    |> List.filter_map (Io.expose_mutation P0)
  in
  !result @ active_ems @ var_ems |> List.filter_map exposed_to_preview_data

let modify_and_preview ~(state : game_state) ~(who : Player_id.t)
    ~(skip_error : bool) (action_info : action_info) :
    action_info * modify_action_arg =
  let precalc_arg =
    {
      ma_on_time_state = state;
      ma_base = action_info;
      ma_cost = action_info.cost;
      ma_fast = action_info.fast;
      ma_log = action_info.log;
    }
  in
  let actual_arg =
    {
      ma_on_time_state = state;
      ma_base = action_info;
      ma_cost = action_info.cost;
      ma_fast = action_info.fast;
      ma_log = action_info.log;
    }
  in
  if action_info.validity <> Action_validity.Valid then (action_info, actual_arg)
  else
    let sim = create_sim state ~skip_error in
    List.iter
      (fun ev_name ->
        precalculate_event sim
          (Queued_event (ev_name, Arg_modify_action precalc_arg)))
      [
        Ev_modify_action_0;
        Ev_modify_action_1;
        Ev_modify_action_2;
        Ev_modify_action_3;
        Ev_modify_action_4;
      ];
    let modified = eval_action_info precalc_arg in
    let final_modified =
      match modified.base with
      | Act_use_skill u ->
          let p = get_player sim.mutator.state who in
          let active_ch =
            List.nth p.characters (Core_utils.get_active_character_index p)
          in
          let caller_area =
            State_mutator.get_entity_area sim.mutator active_ch.id
          in
          preview_event sim
            (Queued_event
               ( Ev_on_before_use_skill,
                 Arg_use_skill
                   {
                     on_time_state = sim.mutator.state;
                     caller_area;
                     skill = u.skill;
                   } ));
          preview_skill sim u.skill (Arg_initiative { targets = u.targets });
          preview_event sim
            (Queued_event
               ( Ev_on_use_skill,
                 Arg_use_skill
                   {
                     on_time_state = sim.mutator.state;
                     caller_area;
                     skill = u.skill;
                   } ));
          let main_damage_target_id = get_main_damage_target_id sim in
          {
            modified with
            base = Act_use_skill { u with main_damage_target_id };
          }
      | Act_play_card pc ->
          if
            Nerd_typings.Dice_requirement.get_or_zero Dice_req_type.Legend
              modified.cost
            > 0
          then
            ignore
              (State_mutator.mutate sim.mutator
                 (Set_player_flag
                    { who; flag_name = Flag_legend_used; value = true }));
          preview_event sim
            (Queued_event
               ( Ev_on_before_play_card,
                 Arg_play_card
                   { on_time_state = sim.mutator.state; action = modified } ));
          if pc.will_be_effectless then
            ignore
              (State_mutator.mutate sim.mutator
                 (Remove_entity
                    {
                      from =
                        Area_hands { who; card_id = any_id pc.skill.caller };
                      old_state = pc.skill.caller;
                      reason = Remove_event_card_play_no_effect;
                    }))
          else
            preview_skill sim pc.skill (Arg_initiative { targets = pc.targets });
          preview_event sim
            (Queued_event
               ( Ev_on_play_card,
                 Arg_play_card
                   { on_time_state = sim.mutator.state; action = modified } ));
          modified
      | Act_switch_active s ->
          let batch, ops =
            Primitive_operations.create_batch ~mutator:sim.mutator
              ~mode:Log.Preview
          in
          ops.switch_active who s.to_char ();
          let evs, _ = Event_batch.finish_events batch in
          List.iter (preview_event sim) evs;
          modified
      | Act_elemental_tuning t ->
          let arg =
            Arg_dispose
              {
                on_time_state = sim.mutator.state;
                entity = St_entity t.card;
                reason = Remove_elemental_tuning;
                from = Area_hands { who; card_id = t.card.id };
                via = None;
              }
          in
          ignore
            (State_mutator.mutate sim.mutator
               (Remove_entity
                  {
                    from = Area_hands { who; card_id = t.card.id };
                    old_state = St_entity t.card;
                    reason = Remove_elemental_tuning;
                  }));
          preview_event sim (Queued_event (Ev_on_dispose, arg));
          modified
      | Act_declare_end _ ->
          ignore
            (State_mutator.mutate sim.mutator
               (Set_player_flag
                  { who; flag_name = Flag_declared_end; value = true }));
          preview_event sim
            (Queued_event
               ( Ev_on_declare_end,
                 Arg_player { on_time_state = sim.mutator.state; who } ));
          modified
    in
    preview_event sim
      (Queued_event
         ( Ev_on_action,
           Arg_action
             { on_time_state = sim.mutator.state; action = final_modified } ));
    let preview = get_preview_data sim in
    ({ final_modified with preview }, actual_arg)
