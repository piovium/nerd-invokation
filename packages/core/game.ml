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

open Nerd_typings
open Common_enums
module Dice = Nerd_utils.Dice
open Core_types

type player_config = { always_omni : bool; allow_tuning_any_dice : bool }

let default_player_config =
  { always_omni = false; allow_tuning_any_dice = false }

type error_level = Throw_all | Tolerate_preview | Skip_phase
type game_option = { error_level : error_level }

let default_game_option = { error_level = Tolerate_preview }
let initial_id_iter = -500_000

let shuffle_with_seed seed lst =
  let arr = Array.of_list lst in
  let r = ref seed in
  for i = Array.length arr - 1 downto 1 do
    r := Random.next_random !r;
    let j = !r mod (i + 1) in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done;
  (Array.to_list arr, !r)

let create_initial_state ?(config = default_game_config ())
    ?(version = Version.current_version) ~(data : game_data)
    (decks : Deck.t * Deck.t) : game_state =
  let id_iter = ref initial_id_iter in
  let alloc_id () =
    let id = !id_iter in
    decr id_iter;
    id
  in
  let rng = ref config.random_seed in
  let init_vars (var_configs : Tags.variable_config StrMap.t) =
    StrMap.map
      (fun (cfg : Tags.variable_config) -> cfg.initial_value)
      var_configs
  in
  let build_player who (deck : Deck.t) : player_state =
    let characters =
      List.map
        (fun cid ->
          match IntMap.find_opt cid data.characters with
          | None ->
              raise
                (Error.Data_error
                   (Printf.sprintf "Character %d not found in data" cid))
          | Some def ->
              {
                id = alloc_id ();
                definition = def;
                entities = [];
                variables = init_vars def.var_configs;
              })
        deck.characters
    in
    let initial_pile =
      List.map
        (fun eid ->
          match IntMap.find_opt eid data.entities with
          | None ->
              raise
                (Error.Data_error
                   (Printf.sprintf "Card %d not found in data" eid))
          | Some def -> def)
        deck.cards
    in
    let pile_defs =
      if deck.no_shuffle then initial_pile
      else
        let shuffled, next_rng = shuffle_with_seed !rng initial_pile in
        rng := next_rng;
        shuffled
    in
    let pile =
      List.map
        (fun (def : entity_definition) ->
          {
            id = alloc_id ();
            definition = def;
            entry_status = Settled;
            variables = init_vars def.var_configs;
            attachments = [];
          })
        pile_defs
    in
    {
      who;
      initial_pile;
      pile;
      active_character_id = 0;
      hands = [];
      characters;
      combat_statuses = [];
      supports = [];
      summons = [];
      dice = [];
      declared_end = false;
      has_defeated = false;
      can_charged = false;
      legend_used = false;
      skip_next_turn = false;
      defeated_switching = false;
      plunging_status = Plunging_none;
      round_skill_log = IntMap.empty;
      phase_damage_log = [];
      phase_reaction_log = [];
      removed_entities = [];
    }
  in
  let d0, d1 = decks in
  let p0 = build_player P0 d0 in
  let p1 = build_player P1 d1 in
  {
    data;
    config;
    version_behavior = get_version_behavior version;
    iterators = { random = !rng; id = !id_iter };
    phase = Init_hands;
    prev_phase = None;
    round_number = 0;
    current_turn = P0;
    winner = None;
    players = (p0, p1);
    extensions = [];
  }

let available_actions ~(mutator : State_mutator.t) ~(option : game_option)
    ~(player_configs : player_config * player_config) :
    (action_info * modify_action_arg) list =
  let who = mutator.state.current_turn in
  let p = get_player mutator.state who in
  let p_cfg =
    match who with
    | Player_id.P0 -> fst player_configs
    | Player_id.P1 -> snd player_configs
  in
  let active_ch =
    List.nth p.characters (Core_utils.get_active_character_index p)
  in
  let result = ref [] in
  let push x = result := !result @ [ x ] in
  (* 1. Initiative Skills *)
  let skill_disabled = Core_utils.is_skill_disabled active_ch in
  List.iter
    (fun (caller, sk) ->
      match sk.initiative_config with
      | None -> ()
      | Some cfg ->
          let skill_info = { caller; definition = sk; request_by = None } in
          let base =
            {
              base =
                Act_use_skill
                  {
                    who;
                    skill = skill_info;
                    targets = [];
                    main_damage_target_id = None;
                  };
              original_cost = cfg.required_cost;
              cost = cfg.required_cost;
              original_fast = cfg.should_fast;
              fast = cfg.should_fast;
              validity = Valid;
              auto_selected_dice = [];
              log = "";
              preview = [];
            }
          in
          if skill_disabled then push { base with validity = Disabled }
          else
            let qops =
              Primitive_operations.create_query_ops ~mutator ~mode:Log.Normal
            in
            let all_targets = cfg.get_target qops skill_info in
            if all_targets = [] then push { base with validity = NoTarget }
            else
              List.iter
                (fun arg ->
                  let qops2 =
                    Primitive_operations.create_query_ops ~mutator
                      ~mode:Log.Normal
                  in
                  if not (sk.filter qops2 skill_info (Arg_initiative arg)) then
                    push { base with validity = ConditionNotMet }
                  else
                    push
                      {
                        base with
                        base =
                          Act_use_skill
                            {
                              who;
                              skill = skill_info;
                              targets = arg.targets;
                              main_damage_target_id = None;
                            };
                        validity = Valid;
                      })
                all_targets)
    (Core_utils.initiative_skills_of_player p);
  (* 2. Cards & Elemental Tuning *)
  let default_tuned =
    Option.value ~default:Dice_type.Omni
      (Core_utils.element_of_character active_ch.definition)
  in
  let void_1 = Dice_requirement.of_list [ (Void, 1) ] in
  List.iter
    (fun (card : entity_state) ->
      let mods = Core_utils.apply_attachment_modifications mutator.state card in
      (match Core_utils.play_skill_of_card card.definition with
      | None -> ()
      | Some sk ->
          let cfg = Option.get sk.initiative_config in
          let skill_info =
            { caller = St_entity card; definition = sk; request_by = None }
          in
          let base =
            {
              base =
                Act_play_card
                  {
                    who;
                    skill = skill_info;
                    targets = [];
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
          let qops =
            Primitive_operations.create_query_ops ~mutator ~mode:Log.Normal
          in
          let all_targets =
            if
              card.definition.entity_type = Tags.Support
              && List.length p.supports
                 >= mutator.state.config.max_supports_count
            then List.map (fun s -> { targets = [ St_entity s ] }) p.supports
            else cfg.get_target qops skill_info
          in
          if all_targets = [] then push { base with validity = NoTarget }
          else
            List.iter
              (fun arg ->
                let qops2 =
                  Primitive_operations.create_query_ops ~mutator
                    ~mode:Log.Normal
                in
                if not (sk.filter qops2 skill_info (Arg_initiative arg)) then
                  push { base with validity = ConditionNotMet }
                else
                  push
                    {
                      base with
                      base =
                        Act_play_card
                          {
                            who;
                            skill = skill_info;
                            targets = arg.targets;
                            will_be_effectless = mods.will_be_effectless;
                          };
                      validity = Valid;
                    })
              all_targets);
      push
        {
          base =
            Act_elemental_tuning
              {
                who;
                card;
                result = Option.value ~default:default_tuned mods.tuned_to_type;
                allow_tuning_any_dice = p_cfg.allow_tuning_any_dice;
              };
          original_cost = void_1;
          cost = void_1;
          original_fast = true;
          fast = true;
          validity = (if mods.disable_tuning then Disabled else Valid);
          auto_selected_dice = [];
          log = "";
          preview = [];
        })
    p.hands;
  (* 3. Switch Active *)
  List.iter
    (fun (ch : character_state) ->
      if get_var_or_zero "alive" (St_character ch) = 1 && ch.id <> active_ch.id
      then
        push
          {
            base =
              Act_switch_active
                {
                  who;
                  from_char = Some active_ch;
                  via = None;
                  to_char = ch;
                  from_reaction = false;
                  fast = Some false;
                };
            original_cost = void_1;
            cost = void_1;
            original_fast = false;
            fast = false;
            validity = Valid;
            auto_selected_dice = [];
            log = "";
            preview = [];
          })
    p.characters;
  (* 4. Declare End *)
  push
    {
      base = Act_declare_end { who };
      original_cost = Dice_requirement.empty;
      cost = Dice_requirement.empty;
      original_fast = false;
      fast = false;
      validity = Valid;
      auto_selected_dice = [];
      log = "";
      preview = [];
    };
  let skip_error =
    match option.error_level with
    | Tolerate_preview | Skip_phase -> true
    | Throw_all -> false
  in
  List.map
    (fun act ->
      let mod_act, actual_arg =
        Action_previewer.modify_and_preview ~state:mutator.state ~who
          ~skip_error act
      in
      let final_act =
        Core_utils.apply_auto_selected_dice_to_action mod_act p
          ~allow_tuning_any_dice:p_cfg.allow_tuning_any_dice
      in
      (final_act, actual_arg))
    !result

exception Game_end_interrupt

let interrupt_if_ended (mutator : State_mutator.t) =
  if mutator.state.phase = Game_end then raise Game_end_interrupt

let resolve_event_exn mutator ev =
  Skill_resolver.resolve_events mutator Log.Normal [ ev ];
  interrupt_if_ended mutator

let resolve_skill_exn mutator skill_info arg =
  Skill_resolver.resolve_skill mutator Log.Normal skill_info arg;
  interrupt_if_ended mutator

let switch_active_exn mutator who target fast =
  let batch, ops =
    Primitive_operations.create_batch ~mutator ~mode:Log.Normal
  in
  ops.switch_active who target ?fast ();
  let evs, _ = Event_batch.finish_events batch in
  Skill_resolver.resolve_events mutator Log.Normal evs;
  interrupt_if_ended mutator

let draw_cards_exn mutator who count =
  let batch, ops =
    Primitive_operations.create_batch ~mutator ~mode:Log.Normal
  in
  ignore (ops.draw_cards who count);
  let evs, _ = Event_batch.finish_events batch in
  Skill_resolver.resolve_events mutator Log.Normal evs;
  interrupt_if_ended mutator

let run_init_hands (mutator : State_mutator.t) : phase_type =
  State_mutator.with_sub_log mutator Log.Phase "In initHands phase:" (fun () ->
      let cfg = mutator.state.config in
      draw_cards_exn mutator P0 cfg.initial_hands_count;
      draw_cards_exn mutator P1 cfg.initial_hands_count;
      State_mutator.notify_and_pause mutator;
      Primitive_operations.switch_hands_player mutator P0;
      Primitive_operations.switch_hands_player mutator P1;
      Init_actives)

let run_init_actives (mutator : State_mutator.t) : phase_type =
  State_mutator.with_sub_log mutator Log.Phase "In initActive phase:" (fun () ->
      let chosen =
        Primitive_operations.choose_active_players mutator [ P0; P1 ]
      in
      let a0, a1 = (List.nth chosen 0, List.nth chosen 1) in
      switch_active_exn mutator P0 a0 None;
      switch_active_exn mutator P1 a1 None;
      resolve_event_exn mutator
        (Queued_event (Ev_on_battle_begin, Arg_plain mutator.state));
      ignore (State_mutator.mutate mutator Step_round);
      Roll)

let run_roll_phase (mutator : State_mutator.t) player_configs : phase_type =
  State_mutator.with_sub_log mutator Log.Phase
    (Printf.sprintf "In roll phase (round %d):" mutator.state.round_number)
    (fun () ->
      resolve_event_exn mutator
        (Queued_event (Ev_on_round_begin, Arg_plain mutator.state));
      let roll_params =
        List.map
          (fun who ->
            let mr =
              {
                mr_on_time_state = mutator.state;
                mr_who = who;
                mr_fixed_dice = [];
                mr_extra_reroll_count = 0;
                mr_log = "";
              }
            in
            resolve_event_exn mutator
              (Queued_event (Ev_modify_roll, Arg_modify_roll mr));
            (who, mr.mr_fixed_dice, 1 + mr.mr_extra_reroll_count))
          [ Player_id.P0; Player_id.P1 ]
      in
      List.iter
        (fun (who, fixed, count) ->
          let p_cfg =
            match who with
            | Player_id.P0 -> fst player_configs
            | Player_id.P1 -> snd player_configs
          in
          let random_cnt =
            max 0 (mutator.state.config.initial_dice_count - List.length fixed)
          in
          let init_dice =
            fixed
            @ State_mutator.random_dice mutator random_cnt p_cfg.always_omni
          in
          ignore
            (State_mutator.mutate mutator
               (Reset_dice
                  {
                    who;
                    value = init_dice;
                    reason = Dice_roll;
                    conversion_target_hint = None;
                  }));
          State_mutator.notify mutator;
          Primitive_operations.reroll_player mutator who count)
        roll_params;
      Action)

let remove_dice_exact dice to_remove =
  let rem = ref dice in
  let missing = ref None in
  List.iter
    (fun dt ->
      if Option.is_none !missing then
        let rec drop acc = function
          | [] ->
              missing := Some dt;
              List.rev acc
          | x :: xs ->
              if Dice_type.equal x dt then List.rev_append acc xs
              else drop (x :: acc) xs
        in
        rem := drop [] !rem)
    to_remove;
  match !missing with None -> Ok !rem | Some dt -> Error dt

let run_action_phase (mutator : State_mutator.t) option player_configs :
    phase_type =
  if mutator.state.prev_phase = Some Roll then
    resolve_event_exn mutator
      (Queued_event (Ev_on_action_phase, Arg_plain mutator.state));
  let who = mutator.state.current_turn in
  let p () = get_player mutator.state who in
  let active_ch () =
    let pl = p () in
    List.nth pl.characters (Core_utils.get_active_character_index pl)
  in
  let p_cfg =
    match who with
    | Player_id.P0 -> fst player_configs
    | Player_id.P1 -> snd player_configs
  in
  if (p ()).declared_end then ignore (State_mutator.mutate mutator Switch_turn)
  else if (p ()).skip_next_turn then (
    ignore
      (State_mutator.mutate mutator
         (Set_player_flag
            { who; flag_name = Flag_skip_next_turn; value = false }));
    ignore (State_mutator.mutate mutator Switch_turn))
  else
    State_mutator.with_sub_log mutator Log.Phase
      (Printf.sprintf "In action phase (round %d, turn %d):"
         mutator.state.round_number (Player_id.to_int who))
      (fun () ->
        resolve_event_exn mutator
          (Queued_event
             ( Ev_on_before_action,
               Arg_player { on_time_state = mutator.state; who } ));
        ignore
          (State_mutator.mutate mutator
             (Set_player_flag
                {
                  who;
                  flag_name = Flag_can_charged;
                  value = List.length (p ()).dice mod 2 = 0;
                }));
        ignore (State_mutator.mutate mutator Clear_phase_logs);
        let repl_arg = Arg_player { on_time_state = mutator.state; who } in
        match
          Skill_resolver.find_replacement_skill mutator Log.Normal repl_arg
        with
        | Some repl_skill ->
            resolve_skill_exn mutator repl_skill repl_arg;
            ignore (State_mutator.mutate mutator Switch_turn)
        | None -> (
            let actions_and_args =
              available_actions ~mutator ~option ~player_configs
            in
            let pb_actions =
              List.map (fun (a, _) -> Io.expose_action a) actions_and_args
            in
            match
              Primitive_operations.perform_player_rpc mutator who
                (`Action pb_actions)
            with
            | `Action resp ->
                if
                  resp.chosen_action_index < 0
                  || resp.chosen_action_index >= List.length actions_and_args
                then
                  raise (Error.Io_error (who, "User chosen index out of range"));
                let action_info, actual_arg =
                  List.nth actions_and_args resp.chosen_action_index
                in
                if action_info.validity <> Valid then
                  raise
                    (Error.Io_error
                       ( who,
                         "User-selected action is invalid: "
                         ^ Action_validity.show action_info.validity ));
                let used_dice =
                  List.map
                    (fun d ->
                      match Dice_type.of_proto d with
                      | Some dt -> dt
                      | None ->
                          raise
                            (Error.Io_error
                               (who, "Invalid unspecified die in action")))
                    resp.used_dice
                in
                (match remove_dice_exact (p ()).dice used_dice with
                | Error _ ->
                    raise
                      (Error.Io_error (who, "Selected dice not found in player"))
                | Ok _ -> ());
                List.iter
                  (fun ev_name ->
                    resolve_event_exn mutator
                      (Queued_event (ev_name, Arg_modify_action actual_arg)))
                  [
                    Ev_modify_action_0;
                    Ev_modify_action_1;
                    Ev_modify_action_2;
                    Ev_modify_action_3;
                    Ev_modify_action_4;
                  ];
                let final_action = eval_action_info actual_arg in
                if not (Dice.check_dice ~required:final_action.cost used_dice)
                then
                  raise
                    (Error.Io_error
                       (who, "Selected dice does not meet requirement"));
                (match (p_cfg.allow_tuning_any_dice, final_action.base) with
                | false, Act_elemental_tuning t -> (
                    match used_dice with
                    | d :: _
                      when Dice_type.equal d Dice_type.Omni
                           || Dice_type.equal d t.result ->
                        raise
                          (Error.Io_error
                             ( who,
                               "Elemental tuning cannot use omni or active \
                                character's element" ))
                    | _ -> ())
                | _ -> ());
                let should_consume, skip_action =
                  match remove_dice_exact (p ()).dice used_dice with
                  | Ok _ -> (true, false)
                  | Error _ -> (
                      match
                        mutator.state.config.unexpected_insufficient_dice
                      with
                      | Throw ->
                          raise
                            (Error.Core_conflict_error
                               "Selected dice were consumed during action \
                                modification")
                      | Skip_consume -> (false, false)
                      | Skip_action -> (false, true))
                in
                if should_consume then (
                  let remaining =
                    match remove_dice_exact (p ()).dice used_dice with
                    | Ok r -> r
                    | Error _ -> assert false
                  in
                  ignore
                    (State_mutator.mutate mutator
                       (Reset_dice
                          {
                            who;
                            value = remaining;
                            reason = Dice_consume;
                            conversion_target_hint = None;
                          }));
                  let req_energy =
                    Dice_requirement.get_or_zero Dice_req_type.Energy
                      final_action.cost
                  in
                  let cur_energy =
                    get_var_or_zero "energy" (St_character (active_ch ()))
                  in
                  if req_energy > 0 then (
                    if cur_energy < req_energy then
                      raise
                        (Error.Io_error
                           (who, "Active character does not have enough energy"));
                    ignore
                      (State_mutator.mutate mutator
                         (Modify_entity_var
                            {
                              state = St_character (active_ch ());
                              var_name = "energy";
                              value = cur_energy - req_energy;
                              direction = Dir_decrease;
                              out_old_value = 0;
                            })));
                  let req_legend =
                    Dice_requirement.get_or_zero Dice_req_type.Legend
                      final_action.cost
                  in
                  if req_legend > 0 then (
                    if (p ()).legend_used then
                      raise
                        (Error.Io_error (who, "Player has already used legend"));
                    ignore
                      (State_mutator.mutate mutator
                         (Set_player_flag
                            { who; flag_name = Flag_legend_used; value = true }))));
                if not skip_action then (
                  (match final_action.base with
                  | Act_use_skill u ->
                      let caller_area =
                        State_mutator.get_entity_area mutator (active_ch ()).id
                      in
                      resolve_event_exn mutator
                        (Queued_event
                           ( Ev_on_before_use_skill,
                             Arg_use_skill
                               {
                                 on_time_state = mutator.state;
                                 caller_area;
                                 skill = u.skill;
                               } ));
                      resolve_skill_exn mutator u.skill
                        (Arg_initiative { targets = u.targets });
                      resolve_event_exn mutator
                        (Queued_event
                           ( Ev_on_use_skill,
                             Arg_use_skill
                               {
                                 on_time_state = mutator.state;
                                 caller_area;
                                 skill = u.skill;
                               } ))
                  | Act_play_card pc ->
                      resolve_event_exn mutator
                        (Queued_event
                           ( Ev_on_before_play_card,
                             Arg_play_card
                               {
                                 on_time_state = mutator.state;
                                 action = final_action;
                               } ));
                      if pc.will_be_effectless then
                        ignore
                          (State_mutator.mutate mutator
                             (Remove_entity
                                {
                                  from =
                                    Area_hands
                                      { who; card_id = any_id pc.skill.caller };
                                  old_state = pc.skill.caller;
                                  reason = Remove_event_card_play_no_effect;
                                }))
                      else
                        resolve_skill_exn mutator pc.skill
                          (Arg_initiative { targets = pc.targets });
                      resolve_event_exn mutator
                        (Queued_event
                           ( Ev_on_play_card,
                             Arg_play_card
                               {
                                 on_time_state = mutator.state;
                                 action = final_action;
                               } ))
                  | Act_switch_active s ->
                      switch_active_exn mutator who s.to_char
                        (Some final_action.fast)
                  | Act_elemental_tuning t ->
                      let dispose_arg =
                        Arg_dispose
                          {
                            on_time_state = mutator.state;
                            entity = St_entity t.card;
                            reason = Remove_elemental_tuning;
                            from = Area_hands { who; card_id = t.card.id };
                            via = None;
                          }
                      in
                      ignore
                        (State_mutator.mutate mutator
                           (Remove_entity
                              {
                                from = Area_hands { who; card_id = t.card.id };
                                old_state = St_entity t.card;
                                reason = Remove_elemental_tuning;
                              }));
                      ignore
                        (State_mutator.mutate mutator
                           (Reset_dice
                              {
                                who;
                                value = (p ()).dice @ [ t.result ];
                                reason = Dice_elemental_tuning;
                                conversion_target_hint = Some t.result;
                              }));
                      resolve_event_exn mutator
                        (Queued_event (Ev_on_dispose, dispose_arg))
                  | Act_declare_end _ ->
                      ignore
                        (State_mutator.mutate mutator
                           (Set_player_flag
                              {
                                who;
                                flag_name = Flag_declared_end;
                                value = true;
                              }));
                      resolve_event_exn mutator
                        (Queued_event
                           ( Ev_on_declare_end,
                             Arg_player { on_time_state = mutator.state; who }
                           )));
                  resolve_event_exn mutator
                    (Queued_event
                       ( Ev_on_action,
                         Arg_action
                           {
                             on_time_state = mutator.state;
                             action = final_action;
                           } )));
                if not final_action.fast then
                  ignore (State_mutator.mutate mutator Switch_turn)
            | _ ->
                raise
                  (Error.Io_error (who, "Unexpected RPC response for action"))));
  let p0, p1 = mutator.state.players in
  if p0.declared_end && p1.declared_end then (
    List.iter
      (fun w ->
        ignore
          (State_mutator.mutate mutator
             (Set_player_flag
                { who = w; flag_name = Flag_declared_end; value = false })))
      [ Player_id.P0; Player_id.P1 ];
    End)
  else Action

let run_end_phase (mutator : State_mutator.t) : phase_type =
  State_mutator.with_sub_log mutator Log.Phase
    (Printf.sprintf "In end phase (round %d, turn %d):"
       mutator.state.round_number
       (Player_id.to_int mutator.state.current_turn))
    (fun () ->
      resolve_event_exn mutator
        (Queued_event (Ev_on_end_phase, Arg_plain mutator.state));
      List.iter
        (fun w -> draw_cards_exn mutator w 2)
        [
          mutator.state.current_turn; Player_id.flip mutator.state.current_turn;
        ];
      resolve_event_exn mutator
        (Queued_event (Ev_on_round_end, Arg_plain mutator.state));
      List.iter
        (fun w ->
          ignore
            (State_mutator.mutate mutator
               (Set_plunging_status { who = w; value = Plunging_none }));
          ignore
            (State_mutator.mutate mutator
               (Set_player_flag
                  { who = w; flag_name = Flag_has_defeated; value = false })))
        [ Player_id.P0; Player_id.P1 ];
      ignore (State_mutator.mutate mutator Clear_round_logs);
      ignore (State_mutator.mutate mutator Step_round);
      if mutator.state.round_number >= mutator.state.config.max_rounds_count
      then Game_end
      else Roll)

let create_mutator (initial_state : game_state) : State_mutator.t =
  let logger = Log.create () in
  State_mutator.create initial_state
    {
      logger = Some logger;
      on_notify =
        (fun notif ->
          List.iter
            (fun who ->
              let exposed_st = Io.expose_state who notif.update.state in
              let exposed_muts =
                List.filter_map (Io.expose_mutation who)
                  notif.update.state_mutations
                @ notif.exposed_mutations
              in
              let pb_notif =
                Proto.Notification.Notification.make ~state:exposed_st
                  ~mutation:exposed_muts ()
              in
              Game_effects.perform_notify ~who ~notification:pb_notif)
            [ Player_id.P0; Player_id.P1 ]);
      on_pause =
        (fun upd ->
          Game_effects.perform_pause ~state:upd.state
            ~mutations:upd.state_mutations ~can_resume:upd.can_resume);
    }

let got_winner (mutator : State_mutator.t) winner_opt =
  if mutator.State_mutator.state.phase <> Game_end then (
    ignore
      (State_mutator.mutate mutator
         (Change_phase { new_phase = Game_end; out_has_change = false }));
    (match winner_opt with
    | Some w when mutator.state.winner <> Some w ->
        ignore (State_mutator.mutate mutator (Set_winner w))
    | _ -> ());
    State_mutator.notify_and_pause mutator);
  (mutator.state.winner, mutator.state)

let run_game_effects ?(option = default_game_option)
    ?(player_configs = (default_player_config, default_player_config))
    (initial_state : game_state) : Player_id.t option * game_state =
  let mutator = create_mutator initial_state in
  try
    State_mutator.notify_and_pause ~force:true ~can_resume:true mutator;
    let rec loop () =
      match mutator.state.phase with
      | Game_end -> got_winner mutator mutator.state.winner
      | cur_phase ->
          let new_phase =
            try
              match cur_phase with
              | Init_hands -> run_init_hands mutator
              | Init_actives -> run_init_actives mutator
              | Roll -> run_roll_phase mutator player_configs
              | Action -> run_action_phase mutator option player_configs
              | End -> run_end_phase mutator
              | Game_end -> Game_end
            with
            | ( Error.Core_internal_error _ | Error.Data_error _
              | Error.Core_conflict_error _ ) as ex
            when option.error_level = Skip_phase
            ->
              ignore ex;
              cur_phase
          in
          if mutator.state.phase = Game_end then
            got_winner mutator mutator.state.winner
          else (
            ignore
              (State_mutator.mutate mutator
                 (Change_phase { new_phase; out_has_change = false }));
            ignore (State_mutator.mutate mutator Clear_removed_entities);
            ignore (State_mutator.mutate mutator Clear_phase_logs);
            State_mutator.notify_and_pause ~can_resume:true mutator;
            loop ())
    in
    loop ()
  with
  | Game_end_interrupt -> got_winner mutator mutator.state.winner
  | Error.Io_error (who, _) -> got_winner mutator (Some (Player_id.flip who))

module Step_runner = struct
  type step =
    | Needs_rpc of {
        who : Player_id.t;
        request : Proto.Rpc.Request.t;
        resume : Proto.Rpc.Response.t -> step;
      }
    | Finished of { winner : Player_id.t option; state : game_state }

  let start ?(option = default_game_option)
      ?(player_configs = (default_player_config, default_player_config))
      ?(on_notify = fun _ _ -> ()) ?(on_pause = fun _ _ _ -> ())
      (initial_state : game_state) : step =
    let effc : type a.
        a Effect.t -> ((a, step) Effect.Deep.continuation -> step) option =
      function
      | Game_effects.Notify { who; notification } ->
          Some
            (fun k ->
              on_notify who notification;
              Effect.Deep.continue k ())
      | Game_effects.Pause { state; mutations; can_resume } ->
          Some
            (fun k ->
              on_pause state mutations can_resume;
              Effect.Deep.continue k ())
      | Game_effects.Rpc { who; request } ->
          Some
            (fun k ->
              let used = ref false in
              let resume resp =
                if !used then
                  failwith "Step_runner.resume called more than once";
                used := true;
                Effect.Deep.continue k resp
              in
              Needs_rpc { who; request; resume })
      | _ -> None
    in
    Effect.Deep.match_with
      (fun () ->
        let winner, state =
          run_game_effects ~option ~player_configs initial_state
        in
        Finished { winner; state })
      ()
      { retc = (fun s -> s); exnc = raise; effc }
end

let run_with_handlers ?(option = default_game_option)
    ?(player_configs = (default_player_config, default_player_config))
    ?(on_notify = fun _ _ -> ()) ?(on_pause = fun _ _ _ -> ())
    ~(on_rpc : Player_id.t -> Proto.Rpc.Request.t -> Proto.Rpc.Response.t)
    (initial_state : game_state) : Player_id.t option * game_state =
  let rec drive = function
    | Step_runner.Finished res -> (res.winner, res.state)
    | Step_runner.Needs_rpc { who; request; resume } ->
        drive (resume (on_rpc who request))
  in
  drive
    (Step_runner.start ~option ~player_configs ~on_notify ~on_pause
       initial_state)
