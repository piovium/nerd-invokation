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

(* Derived from upstream Genius Invokation TCG card definitions:
   https://github.com/piovium/genius-invokation *)

module Core_reaction = Reaction
open Nerd_typings
open Common_enums
open Core_types
open Card_dsl

let q_opp_active = Query_ast.Dsl.(q (empty_builder |> opp |> active))
let q_opp_standby = Query_ast.Dsl.(q (empty_builder |> opp |> standby))
let q_opp_prev = Query_ast.Dsl.(q (empty_builder |> opp |> prev))
let q_my_active = Query_ast.Dsl.(q (empty_builder |> my |> active))

(* ========================================================================= *)
(* Common reaction & rule entities (upstream commons.gts)                    *)
(* ========================================================================= *)

let resistant_form_def = define_status ~id:100 ~tags:[ Tags.Immune_control ] ()

let frozen_def =
  define_status ~id:106 ~tags:[ Tags.Disable_skill ]
    ~skills:
      [
        make_triggered_skill ~id:10601 ~owner_type:(Owner_entity Tags.Status)
          ~trigger_on:(Trigger_inline Ev_modify_damage_1)
          ~listen:Skill_context.Listen_same_area ~listen_damage_side:`Defender
          ~extra:(fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                let info = eval_damage_info md in
                info.dmg_type = Pyro || info.dmg_type = Physical
            | _ -> false)
          (fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                md.md_increased <- md.md_increased + 2;
                Skill_context.dispose_self c ()
            | _ -> ());
      ]
    ()
  |> with_one_duration

let crystallize_def =
  define_combat_status ~id:111 () |> with_shield ~initial:1 ~max_shield:2

let burning_flame_def =
  define_summon ~id:115
    ~skills:
      [
        make_triggered_skill ~id:11501 ~owner_type:(Owner_entity Tags.Summon)
          ~trigger_on:(Trigger_queued Ev_on_end_phase)
          ~listen:Skill_context.Listen_same_player ~usage_var:"usage" (fun c ->
            Skill_context.consume_usage c ();
            Skill_context.damage c ~target:q_opp_active Pyro 1);
      ]
    ()
  |> with_hint Pyro 1
  |> with_usage ~accumulate:true ~max_append:2 1

let dendro_core_def =
  define_combat_status ~id:116
    ~skills:
      [
        make_triggered_skill ~id:11601
          ~owner_type:(Owner_entity Tags.Combat_status)
          ~trigger_on:(Trigger_inline Ev_modify_damage_1)
          ~listen:Skill_context.Listen_same_player ~listen_damage_side:`Attacker
          ~usage_var:"usage"
          ~extra:(fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                let info = eval_damage_info md in
                (info.dmg_type = Pyro || info.dmg_type = Electro)
                && List.exists
                     (fun (ch : character_state) -> ch.id = info.target.id)
                     (Skill_context.query_chars c q_opp_active)
            | _ -> false)
          (fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                md.md_increased <- md.md_increased + 2;
                Skill_context.consume_usage c ()
            | _ -> ());
      ]
    ()
  |> with_usage 1

let catalyzing_field_def =
  define_combat_status ~id:117
    ~skills:
      [
        make_triggered_skill ~id:11701
          ~owner_type:(Owner_entity Tags.Combat_status)
          ~trigger_on:(Trigger_inline Ev_modify_damage_1)
          ~listen:Skill_context.Listen_same_player ~listen_damage_side:`Attacker
          ~usage_var:"usage"
          ~extra:(fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                let info = eval_damage_info md in
                (info.dmg_type = Electro || info.dmg_type = Dendro)
                && List.exists
                     (fun (ch : character_state) -> ch.id = info.target.id)
                     (Skill_context.query_chars c q_opp_active)
            | _ -> false)
          (fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                md.md_increased <- md.md_increased + 1;
                Skill_context.consume_usage c ()
            | _ -> ());
      ]
    ()
  |> with_usage 2

let thundercloud_def =
  define_summon ~id:205
    ~skills:
      [
        make_triggered_skill ~id:20501 ~owner_type:(Owner_entity Tags.Summon)
          ~trigger_on:(Trigger_queued Ev_on_end_phase)
          ~listen:Skill_context.Listen_same_player ~usage_var:"usage" (fun c ->
            Skill_context.consume_usage c ();
            let dmg_val = Skill_context.self_var c "damageValue" in
            Skill_context.damage c ~target:q_opp_active Electro dmg_val);
      ]
    ()
  |> with_var "damageValue" (var ~force_overwrite:true 2)
  |> with_hint Electro 2
  |> with_usage ~accumulate:true 1

let moondrift_def =
  define_summon ~id:212
    ~skills:
      [
        make_triggered_skill ~id:21201 ~owner_type:(Owner_entity Tags.Summon)
          ~trigger_on:(Trigger_queued Ev_on_end_phase)
          ~listen:Skill_context.Listen_same_player ~usage_var:"usage" (fun c ->
            Skill_context.consume_usage c ();
            let eff = Skill_context.self_var c "effect" in
            Skill_context.damage c ~target:q_opp_active Geo eff);
      ]
    ()
  |> with_var "effect" (var 1)
  |> with_hint Geo 1 |> with_usage 2

let lunar_symphony_def =
  define_event_card ~id:211
    ~cost:(Dice_req.of_list_raw [ (Geo, 2) ])
    (fun c -> ignore (Skill_context.summon c 212))

let satiated_def = define_status ~id:satiated_id () |> with_one_duration

(* ========================================================================= *)
(* Character 1: Diluc (1301)                                                 *)
(* ========================================================================= *)

let pyro_infusion_def =
  define_status ~id:113011
    ~skills:
      [
        make_triggered_skill ~id:11301101 ~owner_type:(Owner_entity Tags.Status)
          ~trigger_on:(Trigger_inline Ev_modify_damage_0)
          ~listen:Skill_context.Listen_same_area ~listen_damage_side:`Attacker
          ~extra:(fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                Core_utils.is_character_initiative_skill md.md_base.via
                && md.md_base.dmg_type = Physical
            | _ -> false)
          (fun c ->
            match c.event_arg with
            | Arg_modify_damage md -> md.md_new_damage_type <- Some Pyro
            | _ -> ());
      ]
    ()
  |> with_duration 2

let diluc_skills =
  [
    make_initiative_skill ~id:13011 ~owner_type:Owner_character
      ~skill_type:(Common Normal)
      ~cost:(Dice_req.of_list_raw [ (Pyro, 1); (Void, 2) ])
      (fun c -> Skill_context.damage c ~target:q_opp_active Physical 2);
    make_initiative_skill ~id:13012 ~owner_type:Owner_character
      ~skill_type:(Common Elemental)
      ~cost:(Dice_req.of_list_raw [ (Pyro, 3) ])
      (fun c ->
        let uses_before =
          let p = Skill_context.my_player c in
          let sid = Skill_context.self_id c in
          match IntMap.find_opt sid p.round_skill_log with
          | None -> 0
          | Some used -> List.length (List.filter (( = ) 13012) used)
        in
        let dmg = if uses_before = 2 then 5 else 3 in
        Skill_context.damage c ~target:q_opp_active Pyro dmg);
    make_initiative_skill ~id:13013 ~owner_type:Owner_character
      ~skill_type:(Common Burst)
      ~cost:(Dice_req.of_list_raw [ (Pyro, 4); (Energy, 3) ])
      ~gain_energy:false
      (fun c ->
        Skill_context.damage c ~target:q_opp_active Pyro 8;
        ignore
          (Skill_context.character_status c 113011
             (query_char_by_id My (Skill_context.self_id c))));
  ]

let diluc_entry =
  make_character_entry ~id:1301 ~health:10 ~energy:3
    ~tags:[ Element Pyro; Weapon Claymore; Nation Mondstadt ]
    ~skill_ids:[ 13011; 13012; 13013 ] ()

(* ========================================================================= *)
(* Character 2: Kaeya (1103)                                                 *)
(* ========================================================================= *)

let icicle_def =
  define_combat_status ~id:111031
    ~skills:
      [
        make_triggered_skill ~id:11103101
          ~owner_type:(Owner_entity Tags.Combat_status)
          ~trigger_on:(Trigger_queued Ev_on_switch_active)
          ~listen:Skill_context.Listen_same_player ~usage_var:"usage" (fun c ->
            Skill_context.consume_usage c ();
            Skill_context.damage c ~target:q_opp_active Cryo 2);
      ]
    ()
  |> with_usage 3

let kaeya_skills =
  [
    make_initiative_skill ~id:11031 ~owner_type:Owner_character
      ~skill_type:(Common Normal)
      ~cost:(Dice_req.of_list_raw [ (Cryo, 1); (Void, 2) ])
      (fun c -> Skill_context.damage c ~target:q_opp_active Physical 2);
    make_initiative_skill ~id:11032 ~owner_type:Owner_character
      ~skill_type:(Common Elemental)
      ~cost:(Dice_req.of_list_raw [ (Cryo, 3) ])
      (fun c -> Skill_context.damage c ~target:q_opp_active Cryo 3);
    make_initiative_skill ~id:11033 ~owner_type:Owner_character
      ~skill_type:(Common Burst)
      ~cost:(Dice_req.of_list_raw [ (Cryo, 4); (Energy, 2) ])
      ~gain_energy:false
      (fun c ->
        Skill_context.damage c ~target:q_opp_active Cryo 1;
        ignore (Skill_context.combat_status c 111031));
  ]

let kaeya_entry =
  make_character_entry ~id:1103 ~health:10 ~energy:2
    ~tags:[ Element Cryo; Weapon Sword; Nation Mondstadt ]
    ~skill_ids:[ 11031; 11032; 11033 ] ()

(* ========================================================================= *)
(* Character 3: Fischl (1401)                                                *)
(* ========================================================================= *)

let oz_def =
  define_summon ~id:114011
    ~skills:
      [
        make_triggered_skill ~id:11401101 ~owner_type:(Owner_entity Tags.Summon)
          ~trigger_on:(Trigger_queued Ev_on_end_phase)
          ~listen:Skill_context.Listen_same_player ~usage_var:"usage" (fun c ->
            Skill_context.consume_usage c ();
            Skill_context.damage c ~target:q_opp_active Electro 1);
      ]
    ()
  |> with_hint Electro 1 |> with_usage 2

let fischl_skills =
  [
    make_initiative_skill ~id:14011 ~owner_type:Owner_character
      ~skill_type:(Common Normal)
      ~cost:(Dice_req.of_list_raw [ (Electro, 1); (Void, 2) ])
      (fun c -> Skill_context.damage c ~target:q_opp_active Physical 2);
    make_initiative_skill ~id:14012 ~owner_type:Owner_character
      ~skill_type:(Common Elemental)
      ~cost:(Dice_req.of_list_raw [ (Electro, 3) ])
      (fun c ->
        Skill_context.damage c ~target:q_opp_active Electro 1;
        ignore (Skill_context.summon c 114011));
    make_initiative_skill ~id:14013 ~owner_type:Owner_character
      ~skill_type:(Common Burst)
      ~cost:(Dice_req.of_list_raw [ (Electro, 3); (Energy, 3) ])
      ~gain_energy:false
      (fun c ->
        Skill_context.damage c ~target:q_opp_standby Piercing 2;
        Skill_context.damage c ~target:q_opp_active Electro 4);
  ]

let fischl_entry =
  make_character_entry ~id:1401 ~health:10 ~energy:3
    ~tags:[ Element Electro; Weapon Bow; Nation Mondstadt ]
    ~skill_ids:[ 14011; 14012; 14013 ] ()

(* ========================================================================= *)
(* Character 4: Sucrose (1501)                                               *)
(* ========================================================================= *)

let large_wind_spirit_def =
  define_summon ~id:115011
    ~skills:
      [
        make_triggered_skill ~id:11501101 ~owner_type:(Owner_entity Tags.Summon)
          ~trigger_on:(Trigger_queued Ev_on_end_phase)
          ~listen:Skill_context.Listen_same_player ~usage_var:"usage" (fun c ->
            Skill_context.consume_usage c ();
            let elem =
              Damage_type.of_int (Skill_context.self_var c "hintIcon")
              |> Option.value ~default:Damage_type.Anemo
            in
            Skill_context.damage c ~target:q_opp_active elem 2);
        make_triggered_skill ~id:11501102 ~owner_type:(Owner_entity Tags.Summon)
          ~trigger_on:(Trigger_queued Ev_on_reaction)
          ~listen:Skill_context.Listen_same_player ~listen_damage_side:`Attacker
          ~extra:(fun c ->
            Skill_context.self_var c "swirled" = 0
            &&
            match c.event_arg with
            | Arg_reaction r ->
                Option.is_some
                  (Core_reaction.get_swirled_element
                     (Some r.rx_info.reaction_type))
            | _ -> false)
          (fun c ->
            match c.event_arg with
            | Arg_reaction r -> (
                match
                  Core_reaction.get_swirled_element
                    (Some r.rx_info.reaction_type)
                with
                | Some elem ->
                    let sid = Skill_context.self_id c in
                    Skill_context.set_var c sid "swirled" 1;
                    Skill_context.set_var c sid "hintIcon"
                      (Damage_type.to_int elem)
                | None -> ())
            | _ -> ());
      ]
    ()
  |> with_var "swirled" (var 0)
  |> with_hint Anemo 2 |> with_usage 3

let sucrose_skills =
  [
    make_initiative_skill ~id:15011 ~owner_type:Owner_character
      ~skill_type:(Common Normal)
      ~cost:(Dice_req.of_list_raw [ (Anemo, 1); (Void, 2) ])
      (fun c -> Skill_context.damage c ~target:q_opp_active Anemo 1);
    make_initiative_skill ~id:15012 ~owner_type:Owner_character
      ~skill_type:(Common Elemental)
      ~cost:(Dice_req.of_list_raw [ (Anemo, 3) ])
      (fun c ->
        Skill_context.damage c ~target:q_opp_active Anemo 3;
        Skill_context.switch_active c q_opp_prev);
    make_initiative_skill ~id:15013 ~owner_type:Owner_character
      ~skill_type:(Common Burst)
      ~cost:(Dice_req.of_list_raw [ (Anemo, 3); (Energy, 2) ])
      ~gain_energy:false
      (fun c ->
        Skill_context.damage c ~target:q_opp_active Anemo 1;
        ignore (Skill_context.summon c 115011));
  ]

let sucrose_entry =
  make_character_entry ~id:1501 ~health:10 ~energy:2
    ~tags:[ Element Anemo; Weapon Catalyst; Nation Mondstadt ]
    ~skill_ids:[ 15011; 15012; 15013 ] ()

(* ========================================================================= *)
(* Action Cards (6 iconic cards)                                             *)
(* ========================================================================= *)

let strategize_def =
  define_event_card ~id:332004
    ~cost:(Dice_req.of_list_raw [ (Aligned, 1) ])
    (fun c -> ignore (Skill_context.draw c 2))

let sweet_madame_def =
  define_food_card ~id:333005 ~injured_only:true (fun c ch ->
      Skill_context.heal c 1 (query_char_by_id My ch.id))

let leave_it_to_me_in_effect_def =
  define_combat_status ~id:303206
    ~skills:
      [
        make_triggered_skill ~id:30320601
          ~owner_type:(Owner_entity Tags.Combat_status)
          ~trigger_on:(Trigger_queued Ev_modify_action_4)
          ~listen:Skill_context.Listen_same_player
          ~extra:(fun c ->
            match c.event_arg with
            | Arg_modify_action ma -> (
                match ma.ma_base.base with
                | Act_switch_active _ -> not ma.ma_fast
                | _ -> false)
            | _ -> false)
          (fun c ->
            match c.event_arg with
            | Arg_modify_action ma ->
                ma.ma_fast <- true;
                Skill_context.dispose_self c ()
            | _ -> ());
      ]
    ()
  |> with_one_duration

let leave_it_to_me_def =
  define_event_card ~id:332006
    ~filter:(fun c ->
      let q_standby = Query_ast.Dsl.(q (empty_builder |> my |> standby)) in
      Skill_context.query_chars c q_standby <> [])
    (fun c -> ignore (Skill_context.combat_status c 303206))

let paimon_def =
  define_support_card ~id:322001
    ~cost:(Dice_req.of_list_raw [ (Aligned, 3) ])
    ~tags:[ Tags.Ally ]
    ~skills:
      [
        make_triggered_skill ~id:32200101
          ~owner_type:(Owner_entity Tags.Support)
          ~trigger_on:(Trigger_queued Ev_on_action_phase)
          ~listen:Skill_context.Listen_same_player ~usage_var:"usage" (fun c ->
            Skill_context.consume_usage c ();
            Skill_context.generate_dice c [ Omni; Omni ]);
      ]
    ()
  |> with_usage 2

let wolfs_gravestone_def =
  define_weapon_card ~id:311303
    ~cost:(Dice_req.of_list_raw [ (Aligned, 3) ])
    ~weapon:Tags.Claymore
    ~skills:
      [
        make_triggered_skill ~id:31130301
          ~owner_type:(Owner_entity Tags.Equipment)
          ~trigger_on:(Trigger_inline Ev_modify_damage_1)
          ~listen:Skill_context.Listen_same_area ~listen_damage_side:`Attacker
          ~extra:(fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                Core_utils.is_character_initiative_skill md.md_base.via
            | _ -> false)
          (fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                let hp =
                  get_var_or_zero "health" (St_character md.md_base.target)
                in
                let bonus = if hp <= 6 then 3 else 1 in
                md.md_increased <- md.md_increased + bonus
            | _ -> ());
      ]
    ()

let lotus_flower_crisp_in_effect_def =
  define_status ~id:303303 ~tags:[ Tags.Barrier ]
    ~skills:
      [
        make_triggered_skill ~id:30330301 ~owner_type:(Owner_entity Tags.Status)
          ~trigger_on:(Trigger_inline Ev_modify_damage_3)
          ~listen:Skill_context.Listen_same_area ~listen_damage_side:`Defender
          (fun c ->
            match c.event_arg with
            | Arg_modify_damage md ->
                md.md_decreased <- md.md_decreased + 3;
                Skill_context.dispose_self c ()
            | _ -> ());
      ]
    ()
  |> with_one_duration

let lotus_flower_crisp_def =
  define_food_card ~id:333003
    ~cost:(Dice_req.of_list_raw [ (Aligned, 1) ])
    (fun c ch ->
      ignore
        (Skill_context.character_status c 303303 (query_char_by_id My ch.id)))

(* ========================================================================= *)
(* Registry Store & Sample Decks                                             *)
(* ========================================================================= *)

let register_all_entities store defs =
  List.fold_left (fun s d -> Registry.register_entity d s) store defs

let register_all_initiative store skills =
  List.fold_left
    (fun s (sk : skill_definition) ->
      Registry.register_initiative_skill
        { id = sk.id; version = default_version; skill = sk }
        s)
    store skills

let register_all_characters store entries =
  List.fold_left (fun s e -> Registry.register_character e s) store entries

let sample_store : Registry.data_store =
  Registry.empty_store |> fun s ->
  register_all_entities s
    [
      resistant_form_def;
      frozen_def;
      crystallize_def;
      burning_flame_def;
      dendro_core_def;
      catalyzing_field_def;
      thundercloud_def;
      moondrift_def;
      lunar_symphony_def;
      satiated_def;
      pyro_infusion_def;
      icicle_def;
      oz_def;
      large_wind_spirit_def;
      strategize_def;
      sweet_madame_def;
      leave_it_to_me_in_effect_def;
      leave_it_to_me_def;
      paimon_def;
      wolfs_gravestone_def;
      lotus_flower_crisp_in_effect_def;
      lotus_flower_crisp_def;
    ]
  |> fun s ->
  register_all_initiative s
    (diluc_skills @ kaeya_skills @ fischl_skills @ sucrose_skills)
  |> fun s ->
  register_all_characters s
    [ diluc_entry; kaeya_entry; fischl_entry; sucrose_entry ]

let sample_data : game_data =
  Registry.resolve
    [ Registry.official_resolver (Version.build_official_version_map ()) ]
    sample_store

let repeat_n n x = List.init n (fun _ -> x)

let sample_action_cards_30 : int list =
  repeat_n 5 332004 @ repeat_n 5 333005 @ repeat_n 5 332006 @ repeat_n 5 322001
  @ repeat_n 5 311303 @ repeat_n 5 333003

let sample_deck_p0 : Nerd_typings.Deck.t =
  {
    characters = [ 1301; 1401; 1501 ];
    cards = sample_action_cards_30;
    no_shuffle = false;
  }

let sample_deck_p1 : Nerd_typings.Deck.t =
  {
    characters = [ 1103; 1401; 1501 ];
    cards = sample_action_cards_30;
    no_shuffle = false;
  }
