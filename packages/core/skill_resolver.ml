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

let skill_used_mutation (skill_info : skill_info) (caller_area : entity_area) :
    Proto.Mutation.ExposedMutation.t =
  let sk = skill_info.definition in
  let skill_type : Proto.Mutation.SkillType.t =
    match sk.skill_type with
    | None -> (
        match sk.owner_type with
        | Owner_attachment -> SKILL_TYPE_TRIGGERED_FROM_ITS_ATTACHMENT
        | Owner_character
          when match sk.trigger_on with
               | Trigger_queued Ev_on_battle_begin -> true
               | _ -> false ->
            SKILL_TYPE_CHARACTER_PASSIVE
        | _ -> SKILL_TYPE_TRIGGERED)
    | Some (Common Normal) -> SKILL_TYPE_NORMAL
    | Some (Common Elemental) -> SKILL_TYPE_ELEMENTAL
    | Some (Common Burst) -> SKILL_TYPE_BURST
    | Some (Common Technique) -> SKILL_TYPE_TECHNIQUE
    | Some Play_card -> SKILL_TYPE_TRIGGERED
  in
  let triggered_on =
    match sk.trigger_on with
    | Trigger_initiative -> None
    | Trigger_inline e -> Some (inline_event_name_to_string e)
    | Trigger_queued e -> Some (queued_event_name_to_string e)
  in
  Proto.Mutation.ExposedMutation.make
    ~mutation:
      (`Skill_used
         (Proto.Mutation.SkillUsedEM.make ~caller_id:(any_id skill_info.caller)
            ~caller_definition_id:(any_def_id skill_info.caller)
            ~skill_definition_id:sk.id ~skill_type
            ~who:(Player_id.to_int (area_who caller_area))
            ?triggered_on ()))
    ()

let collect_triggered_skills (state : game_state) (ev_name : queued_event_name)
    (arg : event_arg) : (any_state * skill_definition) list =
  let prefix =
    match (ev_name, arg) with
    | Ev_on_dispose, Arg_dispose d ->
        any_skills d.entity
        |> List.filter (fun (sk : skill_definition) ->
            sk.trigger_on = Trigger_queued Ev_on_dispose)
        |> List.map (fun sk -> (d.entity, sk))
    | _ -> []
  in
  prefix @ Core_utils.all_skills state (Trigger_queued ev_name)

let find_replacement_skill (mutator : State_mutator.t)
    (mode : Log.resolution_mode) (arg : event_arg) : skill_info option =
  let skills =
    Core_utils.all_skills mutator.state (Trigger_queued Ev_replace_action)
  in
  List.find_map
    (fun (caller, sk) ->
      let info = { caller; definition = sk; request_by = None } in
      let qops = Primitive_operations.create_query_ops ~mutator ~mode in
      if sk.filter qops info arg then Some info else None)
    skills

let invoke_skill (mutator : State_mutator.t) (mode : Log.resolution_mode)
    (skill_info : skill_info) (arg : event_arg) :
    queued_event_or_request list * bool =
  let caller_area =
    try State_mutator.get_entity_area mutator (any_id skill_info.caller)
    with Error.Entity_not_found_error _ -> Area_removed_entities P0
  in
  let sk = skill_info.definition in
  let events_to_resolve, caused_defeat =
    State_mutator.with_batch mutator
      ~leading_exposed:(fun (_, _, show_used) ->
        if show_used then [ skill_used_mutation skill_info caller_area ] else [])
      (fun draft ->
        let orig_state = draft.state in
        let batch, ops =
          Primitive_operations.create_batch ~mutator:draft ~mode
        in
        sk.action ops skill_info arg;
        let evs, defeated = Event_batch.finish_events batch in
        let show_used =
          sk.owner_type <> Owner_extension
          && sk.skill_type <> Some Play_card
          && (Option.is_some sk.initiative_config || draft.state != orig_state)
        in
        (evs, defeated, show_used))
    |> fun (evs, defeated, _) -> (evs, defeated)
  in
  (if Core_utils.is_character_initiative_skill skill_info then
     let who = area_who caller_area in
     let p = get_player mutator.state who in
     let next_plunging =
       if p.plunging_status = Plunging_eligible then Plunging_consumed
       else Plunging_none
     in
     ignore
       (State_mutator.mutate mutator
          (Set_plunging_status { who; value = next_plunging })));
  (events_to_resolve, caused_defeat)

let resolve_play_card_targets (mutator : State_mutator.t)
    (mode : Log.resolution_mode) (who : Player_id.t) (skill_info : skill_info)
    (target_opt : play_card_target) : initiative_skill_arg option =
  match skill_info.definition.initiative_config with
  | None -> None
  | Some cfg -> (
      let qops = Primitive_operations.create_query_ops ~mutator ~mode in
      let p = get_player mutator.state who in
      let candidates =
        match skill_info.caller with
        | St_entity card
          when card.definition.entity_type = Tags.Support
               && List.length p.supports
                  >= mutator.state.config.max_supports_count ->
            List.map (fun s -> { targets = [ St_entity s ] }) p.supports
        | _ -> cfg.get_target qops skill_info
      in
      let valid_candidates =
        List.filter
          (fun cand ->
            let qops2 = Primitive_operations.create_query_ops ~mutator ~mode in
            skill_info.definition.filter qops2 skill_info (Arg_initiative cand))
          candidates
      in
      match target_opt with
      | Target_explicit ts ->
          let ids = List.map any_id ts in
          List.find_opt
            (fun (cand : initiative_skill_arg) ->
              List.map any_id cand.targets = ids)
            valid_candidates
      | Target_skip_if_required ->
          List.find_opt
            (fun (cand : initiative_skill_arg) -> cand.targets = [])
            valid_candidates
      | Target_first -> (
          match valid_candidates with x :: _ -> Some x | [] -> None)
      | Target_random -> (
          match valid_candidates with
          | [] -> None
          | xs ->
              let idx = State_mutator.random_int mutator (List.length xs) in
              Some (List.nth xs idx)))

let rec resolve_skill (mutator : State_mutator.t) (mode : Log.resolution_mode)
    (skill_info : skill_info) (arg : event_arg) =
  if mutator.state.phase = Game_end then ()
  else
    let events_to_resolve, caused_defeat =
      State_mutator.with_sub_log mutator Log.Skill
        (Printf.sprintf "Using skill [skill:%d]" skill_info.definition.id)
        (fun () -> invoke_skill mutator mode skill_info arg)
    in
    if mutator.state.phase = Game_end then ()
    else (
      (match (skill_info.caller, skill_info.definition.trigger_on) with
      | St_character ch, Trigger_initiative -> (
          ignore
            (State_mutator.mutate mutator
               (Push_round_skill_log
                  { caller = ch; skill_id = skill_info.definition.id }));
          match skill_info.definition.initiative_config with
          | Some cfg when cfg.gain_energy ->
              let latest_ch = Core_utils.get_entity_by_id mutator.state ch.id in
              let is_alive = get_var_or_zero "alive" latest_ch = 1 in
              if is_alive && Option.is_none ch.definition.special_energy then (
                let energy = get_var_or_zero "energy" latest_ch in
                let max_energy = get_var_or_zero "maxEnergy" latest_ch in
                ignore
                  (State_mutator.mutate mutator
                     (Modify_entity_var
                        {
                          state = latest_ch;
                          var_name = "energy";
                          value = min (energy + 1) max_energy;
                          direction = Dir_increase;
                          out_old_value = 0;
                        }));
                State_mutator.notify_and_pause mutator)
          | _ -> ())
      | _ -> ());
      resolve_events mutator mode events_to_resolve;
      if mutator.state.phase <> Game_end && caused_defeat then
        let defeated_players =
          [ Player_id.P0; Player_id.P1 ]
          |> List.filter (fun who ->
              let p = get_player mutator.state who in
              match Core_utils.get_active_character_opt p with
              | Some ac -> get_var_or_zero "alive" (St_character ac) = 0
              | None -> false)
        in
        if defeated_players <> [] then (
          let prev_flags =
            List.map
              (fun w -> (w, (get_player mutator.state w).defeated_switching))
              [ Player_id.P0; Player_id.P1 ]
          in
          List.iter
            (fun w ->
              ignore
                (State_mutator.mutate mutator
                   (Set_player_flag
                      {
                        who = w;
                        flag_name = Flag_defeated_switching;
                        value = true;
                      })))
            defeated_players;
          let choices =
            Primitive_operations.choose_active_players mutator defeated_players
          in
          let ordered =
            [
              mutator.state.current_turn;
              Player_id.flip mutator.state.current_turn;
            ]
            |> List.filter_map (fun w ->
                let rec find ps cs =
                  match (ps, cs) with
                  | p :: ps', c :: cs' ->
                      if Player_id.equal p w then Some (w, c) else find ps' cs'
                  | _ -> None
                in
                find defeated_players choices)
          in
          List.iter
            (fun (w, target_ch) ->
              let batch, ops =
                Primitive_operations.create_batch ~mutator ~mode
              in
              ops.switch_active w target_ch ();
              let evs, _ = Event_batch.finish_events batch in
              resolve_events mutator mode evs)
            ordered;
          List.iter
            (fun (w, prev_v) ->
              ignore
                (State_mutator.mutate mutator
                   (Set_player_flag
                      {
                        who = w;
                        flag_name = Flag_defeated_switching;
                        value = prev_v;
                      })))
            prev_flags))

and resolve_events (mutator : State_mutator.t) (mode : Log.resolution_mode)
    (events : queued_event_or_request list) =
  List.iter
    (fun ev ->
      if mutator.state.phase = Game_end then ()
      else
        let ev_label =
          match ev with
          | Queued_event (name, _) -> queued_event_name_to_string name
          | Queued_request req -> (
              match req with
              | Req_switch_hands _ -> "requestSwitchHands"
              | Req_select_card _ -> "requestSelectCard"
              | Req_select_option _ -> "requestSelectOption"
              | Req_adventure _ -> "requestAdventure"
              | Req_reroll _ -> "requestReroll"
              | Req_use_skill _ -> "requestUseSkill"
              | Req_play_card _ -> "requestPlayCard"
              | Req_trigger_end_phase_skill _ -> "requestTriggerEndPhaseSkill")
        in
        let emit_handle is_close =
          State_mutator.notify mutator
            ~exposed_mutations:
              [
                Proto.Mutation.ExposedMutation.make
                  ~mutation:
                    (`Handle_event
                       (Proto.Mutation.HandleEventEM.make ~is_close
                          ~event_name:ev_label ()))
                  ();
              ]
        in
        emit_handle false;
        Fun.protect
          ~finally:(fun () -> emit_handle true)
          (fun () -> resolve_single_event mutator mode ev))
    events

and resolve_single_event (mutator : State_mutator.t)
    (mode : Log.resolution_mode) (ev : queued_event_or_request) =
  match ev with
  | Queued_request (Req_reroll { who; times; _ }) ->
      Primitive_operations.reroll_player mutator who times
  | Queued_request (Req_switch_hands { who; _ }) ->
      Primitive_operations.switch_hands_player mutator who
  | Queued_request (Req_select_option { who; prompt; options; _ }) ->
      let selected_index =
        Primitive_operations.select_option_player mutator who prompt options
      in
      resolve_events mutator mode
        [
          Queued_event
            ( Ev_on_select_option,
              Arg_select_option
                {
                  on_time_state = mutator.state;
                  who;
                  prompt;
                  options;
                  selected_index;
                } );
        ]
  | Queued_request (Req_select_card { via; who; info }) ->
      let def, evs, _ =
        Primitive_operations.select_card_player mutator mode who via info
      in
      resolve_events mutator mode evs;
      resolve_events mutator mode
        [
          Queued_event
            ( Ev_on_select_card,
              Arg_select_card
                { on_time_state = mutator.state; who; selected = def } );
        ]
  | Queued_request (Req_use_skill { request_by; who; requesting_skill_id }) -> (
      let p = get_player mutator.state who in
      match Core_utils.get_active_character_opt p with
      | None -> ()
      | Some active_ch -> (
          if Core_utils.is_skill_disabled active_ch then
            State_mutator.log mutator Log.Other
              "Active character has disableSkill, skipping requestUseSkill"
          else
            let found =
              Core_utils.initiative_skills_of_player ~includes_hidden:true p
              |> List.find_opt (fun (_, (sk : skill_definition)) ->
                  sk.id = requesting_skill_id)
            in
            match found with
            | None -> ()
            | Some (caller, sk) ->
                let skill_info =
                  { caller; definition = sk; request_by = Some request_by }
                in
                let caller_area =
                  State_mutator.get_entity_area mutator (any_id caller)
                in
                let omit_events =
                  match sk.initiative_config with
                  | Some cfg -> cfg.omit_events
                  | None -> false
                in
                if not omit_events then
                  resolve_events mutator mode
                    [
                      Queued_event
                        ( Ev_on_before_use_skill,
                          Arg_use_skill
                            {
                              on_time_state = mutator.state;
                              caller_area;
                              skill = skill_info;
                            } );
                    ];
                resolve_skill mutator mode skill_info
                  (Arg_initiative { targets = [] });
                if not omit_events then
                  resolve_events mutator mode
                    [
                      Queued_event
                        ( Ev_on_use_skill,
                          Arg_use_skill
                            {
                              on_time_state = mutator.state;
                              caller_area;
                              skill = skill_info;
                            } );
                    ]))
  | Queued_request (Req_play_card { request_by; who; card; target; via_select })
    ->
      let played = ref false in
      Fun.protect
        ~finally:(fun () ->
          if via_select && not !played then
            let batch, ops = Primitive_operations.create_batch ~mutator ~mode in
            try
              ops.dispose (St_entity card)
                ~reason:Remove_selected_card_not_played ~direct:true
                ~via:request_by ();
              let evs, _ = Event_batch.finish_events batch in
              resolve_events mutator mode evs
            with Error.Entity_not_found_error _ -> ())
        (fun () ->
          match Core_utils.play_skill_of_card card.definition with
          | None -> ()
          | Some play_sk -> (
              let skill_info =
                {
                  caller = St_entity card;
                  definition = play_sk;
                  request_by = Some request_by;
                }
              in
              match
                resolve_play_card_targets mutator mode who skill_info target
              with
              | None -> ()
              | Some init_arg ->
                  played := true;
                  let mods =
                    Core_utils.apply_attachment_modifications mutator.state card
                  in
                  let action_info : action_info =
                    {
                      base =
                        Act_play_card
                          {
                            who;
                            skill = skill_info;
                            targets = init_arg.targets;
                            will_be_effectless = mods.will_be_effectless;
                          };
                      original_cost = mods.required_cost;
                      cost = mods.required_cost;
                      original_fast = mods.should_fast;
                      fast = mods.should_fast;
                      validity = Valid;
                      auto_selected_dice = [];
                      log = "";
                      preview = [];
                    }
                  in
                  if not via_select then
                    resolve_events mutator mode
                      [
                        Queued_event
                          ( Ev_on_before_play_card,
                            Arg_play_card
                              {
                                on_time_state = mutator.state;
                                action = action_info;
                              } );
                      ];
                  if mods.will_be_effectless then (
                    let batch, ops =
                      Primitive_operations.create_batch ~mutator ~mode
                    in
                    ops.dispose (St_entity card)
                      ~reason:Remove_event_card_play_no_effect ~direct:true
                      ~via:skill_info ();
                    let evs, _ = Event_batch.finish_events batch in
                    resolve_events mutator mode evs)
                  else
                    resolve_skill mutator mode skill_info
                      (Arg_initiative init_arg);
                  if not via_select then
                    resolve_events mutator mode
                      [
                        Queued_event
                          ( Ev_on_play_card,
                            Arg_play_card
                              {
                                on_time_state = mutator.state;
                                action = action_info;
                              } );
                      ]))
  | Queued_request (Req_adventure { via; who }) -> (
      let p = get_player mutator.state who in
      match
        List.find_opt
          (fun (s : entity_state) ->
            List.mem Tags.Adventure_spot s.definition.tags)
          p.supports
      with
      | Some spot ->
          let cur_exp = get_var_or_zero "exp" (St_entity spot) in
          let batch, ops = Primitive_operations.create_batch ~mutator ~mode in
          ops.set_variable (St_entity spot)
            {
              var_name = "exp";
              old_value = cur_exp;
              new_value = cur_exp + 1;
              diff_value = 1;
              direction = Dir_increase;
              cancelled = false;
            }
            via;
          let evs, _ = Event_batch.finish_events batch in
          resolve_events mutator mode evs;
          resolve_events mutator mode
            [
              Queued_event
                ( Ev_on_adventure,
                  Arg_player { on_time_state = mutator.state; who } );
            ]
      | None ->
          let all_spots =
            IntMap.bindings mutator.state.data.entities
            |> List.map snd
            |> List.filter (fun (d : entity_definition) ->
                List.mem Tags.Adventure_spot d.tags)
          in
          let candidates =
            State_mutator.random_subset mutator all_spots
              mutator.state.config.adventure_spot_candidates_count
          in
          if candidates <> [] then (
            let def, evs, _ =
              Primitive_operations.select_card_player mutator mode who via
                (Select_play_card
                   { cards = candidates; target = Target_skip_if_required })
            in
            resolve_events mutator mode evs;
            resolve_events mutator mode
              [
                Queued_event
                  ( Ev_on_select_card,
                    Arg_select_card
                      { on_time_state = mutator.state; who; selected = def } );
              ]))
  | Queued_request (Req_trigger_end_phase_skill { requested_entity; _ }) ->
      let skills =
        any_skills requested_entity
        |> List.filter (fun (sk : skill_definition) ->
            sk.trigger_on = Trigger_queued Ev_on_end_phase)
      in
      let arg = Arg_plain mutator.state in
      List.iter
        (fun sk ->
          let info =
            { caller = requested_entity; definition = sk; request_by = None }
          in
          let qops = Primitive_operations.create_query_ops ~mutator ~mode in
          if sk.filter qops info arg then resolve_skill mutator mode info arg)
        skills
  | Queued_event (ev_name, arg) -> (
      let triggered = collect_triggered_skills mutator.state ev_name arg in
      List.iter
        (fun (caller, sk) ->
          if mutator.state.phase <> Game_end then
            let info = { caller; definition = sk; request_by = None } in
            let qops = Primitive_operations.create_query_ops ~mutator ~mode in
            if sk.filter qops info arg then resolve_skill mutator mode info arg)
        triggered;
      match (ev_name, arg) with
      | Ev_on_use_skill, Arg_use_skill u ->
          let who = area_who u.caller_area in
          let p = get_player mutator.state who in
          if p.plunging_status = Plunging_consumed then
            ignore
              (State_mutator.mutate mutator
                 (Set_plunging_status { who; value = Plunging_none }))
      | _ -> ())
