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
open Core_types

type t = {
  ops : ops_handle;
  skill_info : skill_info;
  event_arg : event_arg;
  called_from_reaction : Reaction.t option;
}

let create ?(called_from_reaction = None) ops skill_info event_arg =
  { ops; skill_info; event_arg; called_from_reaction }

let state c = c.ops.get_state ()
let mode c = c.ops.get_mode ()
let is_preview c = mode c = Log.Preview
let self_id c = any_id c.skill_info.caller
let latest c id = Core_utils.get_entity_by_id (state c) id

let latest_char c id =
  match latest c id with
  | St_character ch -> ch
  | _ ->
      raise
        (Error.Core_internal_error
           (Printf.sprintf "Entity %d is not a character" id))

let latest_entity c id =
  match latest c id with
  | St_entity e -> e
  | _ ->
      raise
        (Error.Core_internal_error
           (Printf.sprintf "Entity %d is not an entity" id))

let self_latest c = latest c (self_id c)
let self_area c = c.ops.get_entity_area (self_id c)
let self_who c = area_who (self_area c)
let my_player c = get_player (state c) (self_who c)
let opp_player c = get_player (state c) (Player_id.flip (self_who c))

let who_player c = function
  | Query_ast.My -> self_who c
  | Query_ast.Opp -> Player_id.flip (self_who c)

let query_all c q = Query_eval.run_query (state c) (self_who c) q

let query_chars c q =
  query_all c q
  |> List.filter_map (function St_character ch -> Some ch | _ -> None)

let query_entities c q =
  query_all c q
  |> List.filter_map (function St_entity e -> Some e | _ -> None)

let query_one c q = match query_all c q with x :: _ -> Some x | [] -> None
let get_var c id name = get_var_or_zero name (latest c id)
let self_var c name = get_var c (self_id c) name

let set_var c ?(direction = Dir_none) id var_name new_value =
  let target = latest c id in
  let old_value = get_var_or_zero var_name target in
  let dir =
    if direction <> Dir_none then direction
    else if new_value > old_value then Dir_increase
    else if new_value < old_value then Dir_decrease
    else Dir_none
  in
  let info =
    {
      var_name;
      old_value;
      new_value;
      diff_value = new_value - old_value;
      direction = dir;
      cancelled = false;
    }
  in
  c.ops.set_variable target info c.skill_info

let add_var c ?(clamp = true) id var_name delta =
  let target = latest c id in
  let old_value = get_var_or_zero var_name target in
  let raw_new = old_value + delta in
  let new_value =
    if clamp then
      match StrMap.find_opt var_name (any_var_configs target) with
      | Some cfg -> Tags.clamp_variable raw_new cfg
      | None -> raw_new
    else raw_new
  in
  let dir =
    if delta > 0 then Dir_increase
    else if delta < 0 then Dir_decrease
    else Dir_none
  in
  set_var c ~direction:dir id var_name new_value

let consume_usage c ?(count = 1) () =
  let sid = self_id c in
  let cur = get_var c sid "usage" in
  let actual = min count cur in
  add_var c sid "usage" (-actual);
  let after = self_latest c in
  match after with
  | St_entity ent
    when ent.definition.dispose_when_usage_is_zero
         && get_var_or_zero "usage" after <= 0 ->
      c.ops.dispose after ~direct:true ~via:c.skill_info ()
  | _ -> ()

let consume_usage_per_round c ?(var_name = "usagePerRound") ?(count = 1) () =
  let sid = self_id c in
  let cur = get_var c sid var_name in
  let actual = min count cur in
  add_var c sid var_name (-actual)

let dispose c ?(reason = Remove_unspecified) ?(direct = false) id =
  c.ops.dispose (latest c id) ~reason ~direct ~via:c.skill_info ()

let dispose_self c ?(reason = Remove_unspecified) () =
  dispose c ~reason ~direct:true (self_id c)

let event_boundary c = c.ops.event_boundary ()

let enabled_lunar_reactions c target_who =
  let attacker_who = Player_id.flip target_who in
  (get_player (state c) attacker_who).characters
  |> List.concat_map (fun (ch : character_state) ->
      ch.definition.enabled_lunar_reactions)

let heal_chars c value chars ~kind =
  List.iter
    (fun (ch : character_state) ->
      let ch' = latest_char c ch.id in
      c.ops.heal value ch' ~via:c.skill_info ~kind)
    chars

let heal c ?(kind = Heal_common) value target_q =
  heal_chars c value (query_chars c target_q) ~kind

let damage_chars c dmg_type value chars =
  match dmg_type with
  | Damage_type.Heal -> heal_chars c value chars ~kind:Heal_common
  | _ ->
      List.iter
        (fun (ch : character_state) ->
          let ch' = latest_char c ch.id in
          let target_who = area_who (c.ops.get_entity_area ch'.id) in
          let target_aura =
            Aura.of_int (get_var_or_zero "aura" (St_character ch'))
            |> Option.value ~default:Aura.None
          in
          c.ops.damage
            {
              dmg_type;
              value;
              source = self_latest c;
              via = c.skill_info;
              target = ch';
              target_aura;
              from_reaction = c.called_from_reaction;
              enabled_lunar_reactions = enabled_lunar_reactions c target_who;
            })
        chars

let damage c ?(target = Query_ast.Dsl.Macros.opp_active) dmg_type value =
  damage_chars c dmg_type value (query_chars c target)

let apply_chars c dmg_type chars =
  List.iter
    (fun (ch : character_state) ->
      let ch' = latest_char c ch.id in
      let target_who = area_who (c.ops.get_entity_area ch'.id) in
      c.ops.apply ch' dmg_type
        {
          from_damage = None;
          via = c.skill_info;
          enabled_lunar_reactions = enabled_lunar_reactions c target_who;
        })
    chars

let apply c dmg_type target_q = apply_chars c dmg_type (query_chars c target_q)

let switch_active c target_q =
  match query_chars c target_q with
  | [] -> ()
  | [ ch ] ->
      let who = area_who (c.ops.get_entity_area ch.id) in
      c.ops.switch_active who (latest_char c ch.id) ~via:c.skill_info
        ~from_reaction:(Option.is_some c.called_from_reaction)
        ()
  | _ ->
      raise
        (Error.Data_error "Expected at most one target when switching active")

let gain_energy c value target_q =
  List.iter
    (fun (ch : character_state) ->
      let ch' = latest_char c ch.id in
      let energy = get_var_or_zero "energy" (St_character ch') in
      let max_energy = get_var_or_zero "maxEnergy" (St_character ch') in
      let final_v = min value (max_energy - energy) in
      ignore
        (c.ops.mutate
           (Modify_entity_var
              {
                state = St_character ch';
                var_name = "energy";
                value = energy + final_v;
                direction = Dir_increase;
                out_old_value = 0;
              })))
    (query_chars c target_q)

let lookup_entity_def c id =
  match IntMap.find_opt id (state c).data.entities with
  | Some d -> d
  | None ->
      raise
        (Error.Data_error (Printf.sprintf "Unknown entity definition id %d" id))

let character_status_def c ?(opts = default_insert_entity_options) def target_q
    =
  List.filter_map
    (fun (ch : character_state) ->
      let who = area_who (c.ops.get_entity_area ch.id) in
      let area = Area_characters { who; character_id = ch.id } in
      snd
        (c.ops.insert_entity_on_stage (Fresh_entity_def def) area c.skill_info
           opts))
    (query_chars c target_q)

let character_status c ?opts id target_q =
  character_status_def c ?opts (lookup_entity_def c id) target_q

let combat_status_def c ?(who = Query_ast.My)
    ?(opts = default_insert_entity_options) def =
  let area = Area_combat_statuses (who_player c who) in
  snd
    (c.ops.insert_entity_on_stage (Fresh_entity_def def) area c.skill_info opts)

let combat_status c ?who ?opts id =
  combat_status_def c ?who ?opts (lookup_entity_def c id)

let summon_def c ?(who = Query_ast.My) ?(opts = default_insert_entity_options)
    def =
  let area = Area_summons (who_player c who) in
  snd
    (c.ops.insert_entity_on_stage (Fresh_entity_def def) area c.skill_info opts)

let summon c ?who ?opts id = summon_def c ?who ?opts (lookup_entity_def c id)

let support_def c ?(who = Query_ast.My) ?(opts = default_insert_entity_options)
    def =
  let area = Area_supports (who_player c who) in
  snd
    (c.ops.insert_entity_on_stage (Fresh_entity_def def) area c.skill_info opts)

let support c ?who ?opts id = support_def c ?who ?opts (lookup_entity_def c id)

let draw c ?(who = Query_ast.My) count =
  c.ops.draw_cards (who_player c who) count

let create_hand_card_def c ?(who = Query_ast.My)
    ?(opts = default_create_entity_options) def =
  c.ops.create_hand_card (who_player c who) def opts

let create_hand_card c ?who ?opts id =
  create_hand_card_def c ?who ?opts (lookup_entity_def c id)

let create_attachment_def c ?(opts = default_create_entity_options) def target_q
    =
  List.filter_map
    (fun (card : entity_state) -> c.ops.create_attachment card def opts)
    (query_entities c target_q)

let create_attachment c ?opts id target_q =
  match IntMap.find_opt id (state c).data.attachments with
  | Some def -> create_attachment_def c ?opts def target_q
  | None ->
      raise
        (Error.Data_error
           (Printf.sprintf "Unknown attachment definition id %d" id))

let generate_dice c ?(who = Query_ast.My) dice =
  c.ops.generate_dice (who_player c who) dice

let convert_dice c ?(who = Query_ast.My) target count =
  c.ops.convert_dice (who_player c who) target count

let use_skill c ?(who = Query_ast.My) skill_id =
  c.ops.enqueue
    (Queued_request
       (Req_use_skill
          {
            request_by = c.skill_info;
            who = who_player c who;
            requesting_skill_id = skill_id;
          }))

let random_choice c = function
  | [] -> raise (Error.Data_error "random_choice on empty list")
  | xs ->
      let idx = c.ops.random_int (List.length xs) in
      List.nth xs idx

let abort_preview c =
  if is_preview c then raise (Error.Preview_aborted "Preview aborted.")

(* EventArg helpers & Triggered skill filter combinators *)

type listen_to =
  | Listen_myself
  | Listen_same_area
  | Listen_same_player
  | Listen_all

let event_on_time_state = function
  | Arg_plain s -> s
  | Arg_player a -> a.on_time_state
  | Arg_modify_roll a -> a.mr_on_time_state
  | Arg_action a -> a.on_time_state
  | Arg_modify_action a -> a.ma_on_time_state
  | Arg_use_skill a -> a.on_time_state
  | Arg_play_card a -> a.on_time_state
  | Arg_switch_active a -> a.on_time_state
  | Arg_hand_card_inserted a -> a.on_time_state
  | Arg_reaction a -> a.rx_on_time_state
  | Arg_modify_reaction a -> a.mrx_on_time_state
  | Arg_generate_dice a -> a.on_time_state
  | Arg_change_variable a -> a.on_time_state
  | Arg_select_card a -> a.on_time_state
  | Arg_select_option a -> a.on_time_state
  | Arg_damage a -> a.dmg_on_time_state
  | Arg_heal a -> a.on_time_state
  | Arg_modify_damage a -> a.md_on_time_state
  | Arg_modify_heal a -> a.mh_on_time_state
  | Arg_modify_zero_health a -> a.zh_on_time_state
  | Arg_enter a -> a.on_time_state
  | Arg_dispose a -> a.on_time_state
  | Arg_revive a -> a.on_time_state
  | Arg_custom a -> a.on_time_state
  | Arg_initiative _ ->
      raise (Error.Core_internal_error "Initiative arg has no on_time_state")

let area_matches_same_area (ops : ops_handle) (caller : any_state)
    (target_area : entity_area) : bool =
  let caller_area = ops.get_entity_area (any_id caller) in
  match (caller_area, target_area) with
  | ( Area_characters { character_id = c1; _ },
      Area_characters { character_id = c2; _ } ) ->
      c1 = c2
  | Area_characters _, _ -> false
  | _, _ -> Player_id.equal (area_who caller_area) (area_who target_area)

let area_matches_same_player (ops : ops_handle) (caller : any_state)
    (target_area : entity_area) : bool =
  let caller_area = ops.get_entity_area (any_id caller) in
  Player_id.equal (area_who caller_area) (area_who target_area)

let check_listen_to (ops : ops_handle) (caller : any_state) (listen : listen_to)
    (target_id : int) : bool =
  match listen with
  | Listen_all -> true
  | Listen_myself -> any_id caller = target_id
  | Listen_same_area ->
      let target_area = ops.get_entity_area target_id in
      area_matches_same_area ops caller target_area
  | Listen_same_player ->
      let target_area = ops.get_entity_area target_id in
      area_matches_same_player ops caller target_area

let make_triggered_filter ?(listen = Listen_same_area)
    ?(listen_damage_side : [ `Auto | `Attacker | `Defender ] = `Auto)
    ?(allow_removed = false) ?(allow_hands = false) ?(allow_pile = false)
    ?(bypass_defeated = false) ?(usage_var : string option)
    ?(extra = fun _ -> true) () : ops_handle -> skill_info -> event_arg -> bool
    =
 fun ops skill_info arg ->
  let state = ops.get_state () in
  let caller =
    try Core_utils.get_entity_by_id state (any_id skill_info.caller)
    with Error.Entity_not_found_error _ -> skill_info.caller
  in
  let area =
    try Some (ops.get_entity_area (any_id caller))
    with Error.Entity_not_found_error _ -> None
  in
  let area_ok =
    match area with
    | None -> allow_removed
    | Some (Area_removed_entities _) -> allow_removed
    | Some (Area_hands _) -> allow_hands
    | Some (Area_pile _) -> allow_pile
    | Some _ -> true
  in
  if not area_ok then false
  else
    let alive_ok =
      if bypass_defeated then true
      else
        match caller with
        | St_character _ -> get_var_or_zero "alive" caller = 1
        | St_entity ent
          when ent.definition.entity_type = Status
               || ent.definition.entity_type = Equipment -> (
            match area with
            | Some (Area_characters { character_id; _ }) -> (
                try
                  let master = Core_utils.get_entity_by_id state character_id in
                  get_var_or_zero "alive" master = 1
                with Error.Entity_not_found_error _ -> true)
            | _ -> true)
        | _ -> true
    in
    if not alive_ok then false
    else
      let usage_ok =
        match usage_var with
        | None -> true
        | Some vn -> get_var_or_zero vn caller > 0
      in
      if not usage_ok then false
      else
        let listen_ok =
          match (listen, arg) with
          | Listen_all, _ -> true
          | _, Arg_damage d -> check_listen_to ops caller listen d.dmg_target.id
          | _, Arg_heal h -> check_listen_to ops caller listen h.info.target.id
          | _, Arg_modify_damage md ->
              let side =
                match listen_damage_side with
                | (`Attacker | `Defender) as s -> s
                | `Auto -> (
                    match skill_info.definition.trigger_on with
                    | Trigger_inline Ev_modify_damage_3 -> `Defender
                    | _ -> `Attacker)
              in
              let target_id =
                match side with
                | `Attacker -> any_id md.md_base.via.caller
                | `Defender -> md.md_base.target.id
              in
              check_listen_to ops caller listen target_id
          | _, Arg_modify_heal mh ->
              check_listen_to ops caller listen mh.mh_base.target.id
          | _, Arg_modify_zero_health zh ->
              check_listen_to ops caller listen zh.zh_target.id
          | _, Arg_dispose d ->
              if listen = Listen_myself then any_id caller = any_id d.entity
              else if listen = Listen_same_area then
                area_matches_same_area ops caller d.from
              else area_matches_same_player ops caller d.from
          | _, Arg_player p ->
              Player_id.equal
                (area_who (ops.get_entity_area (any_id caller)))
                p.who
          | _, Arg_action a ->
              let who =
                match a.action.base with
                | Act_use_skill u -> u.who
                | Act_play_card c -> c.who
                | Act_switch_active s -> s.who
                | Act_elemental_tuning t -> t.who
                | Act_declare_end d -> d.who
              in
              Player_id.equal
                (area_who (ops.get_entity_area (any_id caller)))
                who
          | _, Arg_use_skill u ->
              area_matches_same_area ops caller u.caller_area
          | _, Arg_play_card pc -> (
              match pc.action.base with
              | Act_play_card info ->
                  Player_id.equal
                    (area_who (ops.get_entity_area (any_id caller)))
                    info.who
              | _ -> false)
          | _, Arg_switch_active s ->
              if listen = Listen_myself then any_id caller = s.info.to_char.id
              else
                Player_id.equal
                  (area_who (ops.get_entity_area (any_id caller)))
                  s.info.who
          | _, Arg_hand_card_inserted h ->
              if listen = Listen_myself then any_id caller = h.card.id
              else
                Player_id.equal
                  (area_who (ops.get_entity_area (any_id caller)))
                  h.who
          | _, Arg_generate_dice g ->
              Player_id.equal
                (area_who (ops.get_entity_area (any_id caller)))
                g.who
          | _, Arg_reaction r ->
              let target_id =
                match listen_damage_side with
                | `Defender -> r.rx_info.target.id
                | `Auto | `Attacker -> any_id r.rx_info.via.caller
              in
              check_listen_to ops caller listen target_id
          | _, Arg_enter e ->
              let target_area = ops.get_entity_area (any_id e.info.new_state) in
              if listen = Listen_myself then
                any_id caller = any_id e.info.new_state
              else if listen = Listen_same_area then
                area_matches_same_area ops caller target_area
              else area_matches_same_player ops caller target_area
          | _, Arg_revive r -> check_listen_to ops caller listen r.target.id
          | _, Arg_modify_roll r ->
              Player_id.equal
                (area_who (ops.get_entity_area (any_id caller)))
                r.mr_who
          | _, Arg_modify_action ma ->
              let who =
                match ma.ma_base.base with
                | Act_use_skill u -> u.who
                | Act_play_card c -> c.who
                | Act_switch_active s -> s.who
                | Act_elemental_tuning t -> t.who
                | Act_declare_end d -> d.who
              in
              Player_id.equal
                (area_who (ops.get_entity_area (any_id caller)))
                who
          | _, _ -> true
        in
        if not listen_ok then false else extra (create ops skill_info arg)
