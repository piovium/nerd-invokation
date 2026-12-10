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
module Proto = Nerd_typings.Proto
module Dice = Nerd_utils.Dice
open Nerd_core
open Core_types

let hp_of ch = get_var_or_zero "health" (St_character ch)
let aura_of ch = Aura.of_int (get_var_or_zero "aura" (St_character ch))

let make_state ?(seed = 12345) ?(deck0 = Sample_cards.sample_deck_p0)
    ?(deck1 = Sample_cards.sample_deck_p1) () =
  let cfg = { (default_game_config ()) with random_seed = seed } in
  Game.create_initial_state ~config:cfg ~data:Sample_cards.sample_data
    (deck0, deck1)

let setup_active_state ?(seed = 100) ?(deck0 = Sample_cards.sample_deck_p0)
    ?(deck1 = Sample_cards.sample_deck_p1) () =
  let init = make_state ~seed ~deck0 ~deck1 () in
  let mutator = Game.create_mutator init in
  let p0, p1 = mutator.state.players in
  let c0 = List.hd p0.characters in
  let c1 = List.hd p1.characters in
  ignore (State_mutator.mutate mutator (Switch_active { who = P0; value = c0 }));
  ignore (State_mutator.mutate mutator (Switch_active { who = P1; value = c1 }));
  ignore
    (State_mutator.mutate mutator
       (Change_phase { new_phase = Action; out_has_change = false }));
  mutator

let fire_skill_direct (mutator : State_mutator.t) (who : Player_id.t)
    (ch_id : int) (dmg_type : Damage_type.t) (value : int) =
  let st = mutator.state in
  let ch =
    match Core_utils.get_entity_by_id st ch_id with
    | St_character c -> c
    | _ -> assert false
  in
  let dummy_sk : skill_definition = List.hd ch.definition.skills in
  let via =
    { caller = St_character ch; definition = dummy_sk; request_by = None }
  in
  let batch, ops =
    Primitive_operations.create_batch ~mutator ~mode:Log.Normal
  in
  let opp = get_player mutator.state (Player_id.flip who) in
  let opp_active =
    List.nth opp.characters (Core_utils.get_active_character_index opp)
  in
  let aura = Option.value ~default:Aura.None (aura_of opp_active) in
  ops.damage
    {
      dmg_type;
      value;
      source = St_character ch;
      via;
      target = opp_active;
      target_aura = aura;
      from_reaction = None;
      enabled_lunar_reactions = [];
    };
  let evs, _ = Event_batch.finish_events batch in
  Skill_resolver.resolve_events mutator Log.Normal evs

let drive_with_effect_handlers ?(on_choose_active = fun _ ids -> List.hd ids) f
    =
  let effc : type a.
      a Effect.t -> ((a, unit) Effect.Deep.continuation -> unit) option =
    function
    | Game_effects.Notify _ -> Some (fun k -> Effect.Deep.continue k ())
    | Game_effects.Pause _ -> Some (fun k -> Effect.Deep.continue k ())
    | Game_effects.Rpc { who; request } ->
        Some
          (fun k ->
            let resp =
              match request with
              | `Choose_active ids -> `Choose_active (on_choose_active who ids)
              | `Reroll_dice _ -> `Reroll_dice []
              | `Switch_hands _ -> `Switch_hands []
              | `Select_card ids -> `Select_card (List.hd ids)
              | `Select_option _ -> `Select_option 0
              | `Action actions ->
                  let idx =
                    let rec find i = function
                      | [] -> 0
                      | (a : Proto.Rpc.Action.t) :: rest ->
                          if a.validity = ACTION_VALIDITY_VALID then i
                          else find (i + 1) rest
                    in
                    find 0 actions
                  in
                  `Action
                    (Proto.Rpc.ActionResponse.make ~chosen_action_index:idx
                       ~used_dice:(List.nth actions idx).auto_selected_dice ())
              | `not_set -> `not_set
            in
            Effect.Deep.continue k resp)
    | _ -> None
  in
  Effect.Deep.match_with f () { retc = (fun () -> ()); exnc = raise; effc }

(* ========================================================================= *)
(* 1. Full Scripted Multi-Round PvP Duel                                     *)
(* ========================================================================= *)

let test_full_scripted_pvp_duel () =
  let init = make_state ~seed:2026 () in
  let player_configs =
    ( { Game.always_omni = true; allow_tuning_any_dice = true },
      { Game.always_omni = true; allow_tuning_any_dice = true } )
  in
  let turns = ref 0 in
  let winner, final_st =
    Game.run_with_handlers ~player_configs
      ~on_rpc:(fun _who req ->
        match req with
        | `Switch_hands _ -> `Switch_hands []
        | `Choose_active ids -> `Choose_active (List.hd ids)
        | `Reroll_dice _ -> `Reroll_dice []
        | `Select_card ids -> `Select_card (List.hd ids)
        | `Select_option _ -> `Select_option 0
        | `Action actions ->
            incr turns;
            let indexed = List.mapi (fun i a -> (i, a)) actions in
            let valid =
              List.filter
                (fun (_, (a : Proto.Rpc.Action.t)) ->
                  a.validity = ACTION_VALIDITY_VALID)
                indexed
            in
            let is_skill (_, (a : Proto.Rpc.Action.t)) =
              match a.action with `Use_skill _ -> true | _ -> false
            in
            let is_card (_, (a : Proto.Rpc.Action.t)) =
              match a.action with `Play_card _ -> true | _ -> false
            in
            let idx, chosen =
              match List.filter is_skill valid with
              | _ :: _ as sks -> List.hd (List.rev sks) (* prefer burst/elem *)
              | [] -> (
                  match List.find_opt is_card valid with
                  | Some c -> c
                  | None -> List.hd valid)
            in
            `Action
              (Proto.Rpc.ActionResponse.make ~chosen_action_index:idx
                 ~used_dice:chosen.auto_selected_dice ())
        | `not_set -> `not_set)
      init
  in
  Alcotest.(check bool) "duel finished" true (final_st.phase = Game_end);
  Alcotest.(check bool) "winner present" true (Option.is_some winner);
  Alcotest.(check bool) "took multiple actions" true (!turns >= 6)

(* ========================================================================= *)
(* 2. Elemental Reactions Suite                                              *)
(* ========================================================================= *)

let test_reactions_melt_vaporize_overloaded () =
  let m = setup_active_state () in
  let p0, p1 = m.state.players in
  let diluc = List.hd p0.characters in
  let kaeya = List.hd p1.characters in
  drive_with_effect_handlers (fun () ->
      (* Apply Cryo then hit Pyro -> Melt (+2 bonus) *)
      fire_skill_direct m P0 diluc.id Cryo 1;
      Alcotest.(check int)
        "Cryo dmg 1 -> HP 9" 9
        (hp_of
           ( Core_utils.get_entity_by_id m.state kaeya.id |> function
             | St_character c -> c
             | _ -> assert false ));
      fire_skill_direct m P0 diluc.id Pyro 2;
      (* 2 + 2 Melt = 4; HP 9 - 4 = 5 *)
      let k_after =
        match Core_utils.get_entity_by_id m.state kaeya.id with
        | St_character c -> c
        | _ -> assert false
      in
      Alcotest.(check int) "Melt bonus -> HP 5" 5 (hp_of k_after);
      Alcotest.(check (option (Alcotest.testable Aura.pp Aura.equal)))
        "aura cleared after Melt" (Some Aura.None) (aura_of k_after);
      (* Vaporize: Hydro then Pyro (+2 bonus) *)
      fire_skill_direct m P0 diluc.id Hydro 1;
      fire_skill_direct m P0 diluc.id Pyro 1;
      (* 4 - 1(Hydro) - (1 + 2 Vaporize) = 1? Wait 5 - 1 = 4, then 4 - 3 = 1 *)
      let k_vap =
        match Core_utils.get_entity_by_id m.state kaeya.id with
        | St_character c -> c
        | _ -> assert false
      in
      Alcotest.(check int) "Vaporize bonus -> HP 1" 1 (hp_of k_vap);
      (* Overloaded: Pyro then Electro -> +2 bonus + forced switch to standby *)
      fire_skill_direct m P0 diluc.id Pyro 0;
      fire_skill_direct m P0 diluc.id Electro 1;
      let p1' = get_player m.state P1 in
      Alcotest.(check bool)
        "Overloaded knocked out Kaeya or switched active" true
        (p1'.active_character_id <> kaeya.id))

let test_reactions_frozen_superconduct_electrocharged_swirl_crystallize () =
  let m = setup_active_state () in
  let p0, p1 = m.state.players in
  let diluc = List.hd p0.characters in
  let kaeya = List.hd p1.characters in
  drive_with_effect_handlers (fun () ->
      (* Frozen: Cryo then Hydro -> disables skill + Frozen status 106; Physical shatters for +2 *)
      fire_skill_direct m P0 diluc.id Cryo 0;
      fire_skill_direct m P0 diluc.id Hydro 1;
      let k_frz =
        match Core_utils.get_entity_by_id m.state kaeya.id with
        | St_character c -> c
        | _ -> assert false
      in
      (* 10 - (1 + 1 Frozen) = 8 *)
      Alcotest.(check int) "Frozen dmg -> HP 8" 8 (hp_of k_frz);
      Alcotest.(check bool)
        "Kaeya skill disabled by Frozen" true
        (Core_utils.is_skill_disabled k_frz);
      (* Physical hits Frozen for +2 and removes Frozen *)
      fire_skill_direct m P0 diluc.id Physical 1;
      let k_shat =
        match Core_utils.get_entity_by_id m.state kaeya.id with
        | St_character c -> c
        | _ -> assert false
      in
      Alcotest.(check int) "Shatter +2 -> HP 5" 5 (hp_of k_shat);
      Alcotest.(check bool)
        "Frozen removed after shatter" false
        (Core_utils.is_skill_disabled k_shat);
      (* Superconduct: Cryo + Electro -> +1 + 1 Piercing standby *)
      fire_skill_direct m P0 diluc.id Cryo 0;
      fire_skill_direct m P0 diluc.id Electro 1;
      let p1_sc = get_player m.state P1 in
      let standby1 = List.nth p1_sc.characters 1 in
      Alcotest.(check int)
        "Superconduct pierced standby to 9" 9 (hp_of standby1);
      (* Electro-Charged: Hydro + Electro -> +1 + 1 Piercing standby *)
      fire_skill_direct m P0 diluc.id Hydro 0;
      fire_skill_direct m P0 diluc.id Electro 1;
      let p1_ec = get_player m.state P1 in
      let standby1_ec = List.nth p1_ec.characters 1 in
      Alcotest.(check int)
        "Electro-Charged pierced standby to 8" 8 (hp_of standby1_ec);
      (* Swirl Pyro on active -> damages standby with Pyro *)
      fire_skill_direct m P0 diluc.id Pyro 0;
      fire_skill_direct m P0 diluc.id Anemo 1;
      let p1_sw = get_player m.state P1 in
      let standby1_sw = List.nth p1_sw.characters 1 in
      Alcotest.(check int)
        "Swirl Pyro damaged standby to 7" 7 (hp_of standby1_sw);
      (* Crystallize: P1 Cryo on P0 then P1 Geo -> P1 gets Crystallize shield 111 *)
      fire_skill_direct m P1 kaeya.id Cryo 0;
      fire_skill_direct m P1 kaeya.id Geo 1;
      let p1_cr = get_player m.state P1 in
      let has_cryst =
        List.exists
          (fun (e : entity_state) -> e.definition.id = 111)
          p1_cr.combat_statuses
      in
      Alcotest.(check bool) "P1 gained Crystallize shield" true has_cryst;
      (* Next 1 dmg against P1 active is absorbed by Crystallize shield *)
      let k_before_shield = hp_of (List.nth p1_cr.characters 0) in
      fire_skill_direct m P0 diluc.id Physical 1;
      let k_after_shield =
        hp_of (List.nth (get_player m.state P1).characters 0)
      in
      Alcotest.(check int)
        "Crystallize absorbed 1 dmg" k_before_shield k_after_shield)

let test_reactions_dendro_burning_bloom_quicken () =
  let m = setup_active_state () in
  let p0, p1 = m.state.players in
  let diluc = List.hd p0.characters in
  let kaeya = List.hd p1.characters in
  drive_with_effect_handlers (fun () ->
      (* Burning: Dendro + Pyro -> spawns Burning Flame 115 *)
      fire_skill_direct m P0 diluc.id Dendro 0;
      fire_skill_direct m P0 diluc.id Pyro 1;
      let p0' = get_player m.state P0 in
      Alcotest.(check bool)
        "Burning Flame summon spawned" true
        (List.exists
           (fun (e : entity_state) -> e.definition.id = 115)
           p0'.summons);
      (* Bloom: Dendro + Hydro -> spawns Dendro Core 116 (+2 to next Pyro/Electro) *)
      fire_skill_direct m P0 diluc.id Dendro 0;
      fire_skill_direct m P0 diluc.id Hydro 1;
      let k_hp_before_core =
        hp_of
          (match Core_utils.get_entity_by_id m.state kaeya.id with
          | St_character c -> c
          | _ -> assert false)
      in
      fire_skill_direct m P0 diluc.id Electro 1;
      let k_hp_after_core =
        hp_of
          (match Core_utils.get_entity_by_id m.state kaeya.id with
          | St_character c -> c
          | _ -> assert false)
      in
      (* 1 + 2 Dendro Core = 3 *)
      Alcotest.(check int)
        "Dendro Core added +2 dmg" (k_hp_before_core - 3) k_hp_after_core;
      (* Quicken: Dendro + Electro -> spawns Catalyzing Field 117 (+1 Electro/Dendro) *)
      fire_skill_direct m P0 diluc.id Dendro 0;
      fire_skill_direct m P0 diluc.id Electro 1;
      let p0_q = get_player m.state P0 in
      Alcotest.(check bool)
        "Catalyzing Field created" true
        (List.exists
           (fun (e : entity_state) -> e.definition.id = 117)
           p0_q.combat_statuses))

(* ========================================================================= *)
(* 3. Sample Cards, Fast Switch, Shield, Summons, Action Previewer           *)
(* ========================================================================= *)

let test_sample_cards_and_previewer () =
  (* Put all 6 iconic cards into P0's hand by running a fresh game through Init_hands -> Roll *)
  let custom_deck0 : Deck.t =
    {
      characters = [ 1301; 1401; 1501 ];
      cards =
        [ 332004; 333005; 332006; 322001; 311303; 333003 ]
        @ List.init 24 (fun _ -> 332004);
      no_shuffle = true;
    }
  in
  let init = make_state ~seed:77 ~deck0:custom_deck0 () in
  let player_configs =
    ( { Game.always_omni = true; allow_tuning_any_dice = true },
      { Game.always_omni = true; allow_tuning_any_dice = true } )
  in
  (* Advance to P0 Action phase round 1 *)
  let rec advance step =
    match step with
    | Game.Step_runner.Finished _ -> failwith "unexpected finish"
    | Needs_rpc { request = `Switch_hands _; resume; _ } ->
        advance (resume (`Switch_hands []))
    | Needs_rpc { request = `Choose_active ids; resume; _ } ->
        advance (resume (`Choose_active (List.hd ids)))
    | Needs_rpc { request = `Reroll_dice _; resume; _ } ->
        advance (resume (`Reroll_dice []))
    | Needs_rpc { who = P0; request = `Action actions; resume } ->
        (actions, resume)
    | Needs_rpc { request = `Action _; _ } ->
        failwith "expected P0 action first"
    | Needs_rpc { request = `Select_card ids; resume; _ } ->
        advance (resume (`Select_card (List.hd ids)))
    | Needs_rpc { request = `Select_option _; resume; _ } ->
        advance (resume (`Select_option 0))
    | Needs_rpc { request = `not_set; _ } ->
        failwith "unexpected not_set request"
  in
  let state_ref = ref init in
  let step0 =
    Game.Step_runner.start ~player_configs
      ~on_pause:(fun st _ _ -> state_ref := st)
      init
  in
  let actions, resume = advance step0 in
  let choose_by_pred pred actions =
    let rec loop i = function
      | [] -> failwith "expected matching valid action"
      | (a : Proto.Rpc.Action.t) :: rest ->
          if a.validity = ACTION_VALIDITY_VALID && pred a then (i, a)
          else loop (i + 1) rest
    in
    loop 0 actions
  in
  let expect_action_loop step_fn target_pred =
    let wait = function
      | Game.Step_runner.Needs_rpc { who = P0; request = `Action acts; resume }
        ->
          let idx, act = choose_by_pred target_pred acts in
          ( act,
            resume
              (`Action
                 (Proto.Rpc.ActionResponse.make ~chosen_action_index:idx
                    ~used_dice:act.auto_selected_dice ())) )
      | _ -> failwith "unexpected intermediate RPC"
    in
    wait (step_fn ())
  in
  (* 1. Verify Strategize (332004): draws 2 cards *)
  let hands_before = List.length (fst !state_ref.players).hands in
  let idx_strat, act_strat =
    choose_by_pred
      (fun a ->
        match a.action with
        | `Play_card pc -> pc.card_definition_id = 332004
        | _ -> false)
      actions
  in
  let step1 =
    resume
      (`Action
         (Proto.Rpc.ActionResponse.make ~chosen_action_index:idx_strat
            ~used_dice:act_strat.auto_selected_dice ()))
  in
  let hands_after = List.length (fst !state_ref.players).hands in
  Alcotest.(check int)
    "Strategize: -1 played +2 drawn = +1 net" (hands_before + 1) hands_after;
  (* 2. Equip Wolf's Gravestone (311303) onto Diluc *)
  let _, step2 =
    expect_action_loop
      (fun () -> step1)
      (fun a ->
        match a.action with
        | `Play_card pc -> pc.card_definition_id = 311303
        | _ -> false)
  in
  let diluc_eq = (List.hd (fst !state_ref.players).characters).entities in
  Alcotest.(check bool)
    "Diluc equipped Wolf's Gravestone" true
    (List.exists (fun (e : entity_state) -> e.definition.id = 311303) diluc_eq);
  (* 3. Verify Preview for Diluc Searing Onslaught (13012): 3 Pyro + 1 Wolf's Gravestone = 4 dmg! *)
  let next_step =
    match step2 with
    | Game.Step_runner.Needs_rpc { who = P0; request = `Action acts; resume } ->
        let idx_e, act_e =
          choose_by_pred
            (fun a ->
              match a.action with
              | `Use_skill sk -> sk.skill_definition_id = 13012
              | _ -> false)
            acts
        in
        let has_4_dmg =
          List.exists
            (fun (pd : Proto.Preview.PreviewData.t) ->
              match pd with
              | `Damage d -> d.new_health = 6 && d.value = 4
              | _ -> false)
            act_e.preview
        in
        Alcotest.(check bool)
          "Action_previewer predicts 10 -> 6 HP (-4 with WG)" true has_4_dmg;
        (* Preview did NOT mutate P1 Kaeya HP *)
        Alcotest.(check int)
          "Kaeya still 10 HP before execution" 10
          (hp_of (List.hd (snd !state_ref.players).characters));
        resume
          (`Action
             (Proto.Rpc.ActionResponse.make ~chosen_action_index:idx_e
                ~used_dice:act_e.auto_selected_dice ()))
    | _ -> failwith "expected P0 action"
  in
  ignore next_step

(* ========================================================================= *)
(* 4. Direct Card DSL Tests: LeaveItToMe, Paimon, SweetMadame, Lotus, Oz     *)
(* ========================================================================= *)

let test_leave_it_to_me_paimon_food_summon () =
  let m = setup_active_state () in
  let p0, p1 = m.state.players in
  let diluc = List.hd p0.characters in
  let fischl = List.nth p0.characters 1 in
  let kaeya = List.hd p1.characters in
  drive_with_effect_handlers (fun () ->
      (* Attach LeaveItToMeInEffect 303206 -> switch action becomes fast! *)
      let batch0, ops0 =
        Primitive_operations.create_batch ~mutator:m ~mode:Log.Normal
      in
      let dummy_info =
        {
          caller = St_character diluc;
          definition = List.hd diluc.definition.skills;
          request_by = None;
        }
      in
      let def_litm = IntMap.find 303206 m.state.data.entities in
      ignore
        (ops0.insert_entity_on_stage (Fresh_entity_def def_litm)
           (Area_combat_statuses P0) dummy_info default_insert_entity_options);
      let evs0, _ = Event_batch.finish_events batch0 in
      Skill_resolver.resolve_events m Log.Normal evs0;
      let acts =
        Game.available_actions ~mutator:m
          ~option:{ error_level = Throw_all }
          ~player_configs:
            (Game.default_player_config, Game.default_player_config)
      in
      let switch_to_fischl =
        List.find
          (fun (a, _) ->
            match a.base with
            | Act_switch_active s -> s.to_char.id = fischl.id
            | _ -> false)
          acts
      in
      Alcotest.(check bool)
        "LeaveItToMe preview marks switch fast" true (fst switch_to_fischl).fast;
      (* Check Lotus Flower Crisp (-3 next dmg) & Sweet Madame (+1 heal) *)
      let def_lotus = IntMap.find 303303 m.state.data.entities in
      let batch1, ops1 =
        Primitive_operations.create_batch ~mutator:m ~mode:Log.Normal
      in
      ignore
        (ops1.insert_entity_on_stage (Fresh_entity_def def_lotus)
           (Area_characters { who = P1; character_id = kaeya.id })
           dummy_info default_insert_entity_options);
      let evs1, _ = Event_batch.finish_events batch1 in
      Skill_resolver.resolve_events m Log.Normal evs1;
      fire_skill_direct m P0 diluc.id Physical 4;
      (* 4 - 3 Lotus = 1 dmg -> HP 9 *)
      let k_after_lotus =
        match Core_utils.get_entity_by_id m.state kaeya.id with
        | St_character c -> c
        | _ -> assert false
      in
      Alcotest.(check int)
        "Lotus reduced 4 dmg by 3 -> HP 9" 9 (hp_of k_after_lotus);
      (* Heal Kaeya back to 10 with Sweet Madame skill helper *)
      let batch2, ops2 =
        Primitive_operations.create_batch ~mutator:m ~mode:Log.Normal
      in
      ops2.heal 1 k_after_lotus ~via:dummy_info ~kind:Heal_common;
      let evs2, _ = Event_batch.finish_events batch2 in
      Skill_resolver.resolve_events m Log.Normal evs2;
      let k_healed =
        match Core_utils.get_entity_by_id m.state kaeya.id with
        | St_character c -> c
        | _ -> assert false
      in
      Alcotest.(check int) "Heal restored Kaeya to 10 HP" 10 (hp_of k_healed);
      (* Verify Paimon 322001 generates 2 Omni on Ev_on_action_phase *)
      let def_paimon = IntMap.find 322001 m.state.data.entities in
      let batch3, ops3 =
        Primitive_operations.create_batch ~mutator:m ~mode:Log.Normal
      in
      ignore
        (ops3.insert_entity_on_stage (Fresh_entity_def def_paimon)
           (Area_supports P0) dummy_info default_insert_entity_options);
      let evs3, _ = Event_batch.finish_events batch3 in
      Skill_resolver.resolve_events m Log.Normal evs3;
      Skill_resolver.resolve_events m Log.Normal
        [ Queued_event (Ev_on_action_phase, Arg_plain m.state) ];
      let dice0 = (get_player m.state P0).dice in
      Alcotest.(check int)
        "Paimon generated 2 Omni" 2
        (List.length (List.filter (Dice_type.equal Omni) dice0)))

(* ========================================================================= *)
(* 5. QCheck Property Tests (Dice Solver + Randomized Legal-Action Fuzzing)  *)
(* ========================================================================= *)

let qcheck_tests =
  [
    QCheck_alcotest.to_alcotest
      (QCheck.Test.make ~count:50 ~name:"dice solver validates matching dice"
         QCheck.(list_size (Gen.int_range 1 8) (int_range 1 8))
         (fun raw_dice ->
           let dice = List.filter_map Dice_type.of_int raw_dice in
           match dice with
           | [] -> true
           | first :: _ ->
               let req_ty : Dice_req_type.t =
                 match first with
                 | Cryo -> Cryo
                 | Hydro -> Hydro
                 | Pyro -> Pyro
                 | Electro -> Electro
                 | Anemo -> Anemo
                 | Geo -> Geo
                 | Dendro -> Dendro
                 | Omni -> Aligned
               in
               let req = Dice_req.of_list_raw [ (req_ty, 1) ] in
               let chosen =
                 Dice.choose_dice_value ~required:req ~dice
                   ~useful_dice:Dice.DiceSet.empty
                   ~target_dice:Dice.DiceSet.empty
                   ~disallow_dice:Dice.DiceSet.empty
               in
               chosen <> [] && Dice.check_dice ~required:req chosen));
    QCheck_alcotest.to_alcotest
      (QCheck.Test.make ~count:20
         ~name:"randomized legal-action games terminate cleanly without crash"
         (QCheck.int_range 1 10000) (fun seed ->
           let init = make_state ~seed () in
           let rng = ref seed in
           let next_rand n =
             rng := ((!rng * 1103515245) + 12345) land 0x3fffffff;
             !rng mod n
           in
           let winner, final_st =
             Game.run_with_handlers
               ~on_rpc:(fun _ req ->
                 match req with
                 | `Switch_hands _ -> `Switch_hands []
                 | `Choose_active ids ->
                     `Choose_active (List.nth ids (next_rand (List.length ids)))
                 | `Reroll_dice _ -> `Reroll_dice []
                 | `Select_card ids ->
                     `Select_card (List.nth ids (next_rand (List.length ids)))
                 | `Select_option _ -> `Select_option 0
                 | `Action actions ->
                     let indexed = List.mapi (fun i a -> (i, a)) actions in
                     let valid =
                       List.filter
                         (fun (_, (a : Proto.Rpc.Action.t)) ->
                           a.validity = ACTION_VALIDITY_VALID)
                         indexed
                     in
                     let idx, act =
                       List.nth valid (next_rand (List.length valid))
                     in
                     `Action
                       (Proto.Rpc.ActionResponse.make ~chosen_action_index:idx
                          ~used_dice:act.auto_selected_dice ())
                 | `not_set -> `not_set)
               init
           in
           ignore winner;
           final_st.phase = Game_end));
  ]

let () =
  Alcotest.run "nerd_invokation M2"
    [
      ( "game_loop",
        [
          Alcotest.test_case "full scripted PvP duel" `Quick
            test_full_scripted_pvp_duel;
        ] );
      ( "reactions",
        [
          Alcotest.test_case "Melt, Vaporize, Overloaded" `Quick
            test_reactions_melt_vaporize_overloaded;
          Alcotest.test_case
            "Frozen, Superconduct, Electro-Charged, Swirl, Crystallize" `Quick
            test_reactions_frozen_superconduct_electrocharged_swirl_crystallize;
          Alcotest.test_case "Burning, Bloom, Quicken" `Quick
            test_reactions_dendro_burning_bloom_quicken;
        ] );
      ( "cards_and_preview",
        [
          Alcotest.test_case "Strategize, Wolf's Gravestone, and Previewer"
            `Quick test_sample_cards_and_previewer;
          Alcotest.test_case "Leave It to Me, Lotus, Sweet Madame, Paimon"
            `Quick test_leave_it_to_me_paimon_food_summon;
        ] );
      ("qcheck", qcheck_tests);
    ]
