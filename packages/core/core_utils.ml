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
module Dice = Nerd_utils.Dice
module DiceSet = Dice.DiceSet

let shift_left (lst : 'a list) (idx : int) : 'a list =
  let len = List.length lst in
  if len = 0 then []
  else
    let k = ((idx mod len) + len) mod len in
    CCList.drop k lst @ CCList.take k lst

let get_active_character_index (p : player_state) : int =
  let rec find i = function
    | [] ->
        raise
          (Error.Core_internal_error
             (Printf.sprintf "Invalid active character id %d"
                p.active_character_id))
    | (ch : character_state) :: rest ->
        if ch.id = p.active_character_id then i else find (i + 1) rest
  in
  find 0 p.characters

let get_active_character_opt (p : player_state) : character_state option =
  if p.active_character_id = 0 then None
  else
    List.find_opt
      (fun (ch : character_state) -> ch.id = p.active_character_id)
      p.characters

let get_entity_by_id (state : game_state) (id : int) : any_state =
  let search_player (p : player_state) : any_state option =
    let in_chars =
      List.find_map
        (fun (ch : character_state) ->
          if ch.id = id then Some (St_character ch)
          else
            List.find_map
              (fun (e : entity_state) ->
                if e.id = id then Some (St_entity e) else None)
              ch.entities)
        p.characters
    in
    match in_chars with
    | Some _ -> in_chars
    | None -> (
        let search_entities es =
          List.find_map
            (fun (e : entity_state) ->
              if e.id = id then Some (St_entity e)
              else
                List.find_map
                  (fun (a : attachment_state) ->
                    if a.id = id then Some (St_attachment a) else None)
                  e.attachments)
            es
        in
        let areas =
          [ p.combat_statuses; p.summons; p.supports; p.hands; p.pile ]
        in
        match List.find_map search_entities areas with
        | Some _ as found -> found
        | None ->
            List.find_map
              (fun st ->
                if any_id st = id then Some st
                else
                  match st with
                  | St_entity e ->
                      List.find_map
                        (fun (a : attachment_state) ->
                          if a.id = id then Some (St_attachment a) else None)
                        e.attachments
                  | _ -> None)
              p.removed_entities)
  in
  let p0, p1 = state.players in
  match search_player p0 with
  | Some s -> s
  | None -> (
      match search_player p1 with
      | Some s -> s
      | None -> raise (Error.Entity_not_found_error id))

let get_all_entities_with_area ?(incl_removed = false) (state : game_state) :
    (any_state * entity_area) list =
  let acc = ref [] in
  let append st area = acc := (st, area) :: !acc in
  let shifted_chars who =
    let p = get_player state who in
    let idx =
      try get_active_character_index p with Error.Core_internal_error _ -> 0
    in
    shift_left p.characters idx
  in
  let turn_order = [ state.current_turn; Player_id.flip state.current_turn ] in
  let chars_by_who who = shifted_chars who in
  (* Pass 1: defeated characters and their entities *)
  List.iter
    (fun who ->
      List.iter
        (fun (ch : character_state) ->
          if get_var_or_zero "alive" (St_character ch) = 0 then (
            let area = Area_characters { who; character_id = ch.id } in
            append (St_character ch) area;
            List.iter (fun e -> append (St_entity e) area) ch.entities))
        (chars_by_who who))
    turn_order;
  (* Pass 2: active -> combatStatuses -> standby -> summons -> supports -> hands -> reversed pile -> removed *)
  List.iter
    (fun who ->
      let p = get_player state who in
      let chars = chars_by_who who in
      (match chars with
      | active :: standby ->
          if get_var_or_zero "alive" (St_character active) = 1 then (
            let area = Area_characters { who; character_id = active.id } in
            append (St_character active) area;
            List.iter (fun e -> append (St_entity e) area) active.entities);
          let cs_area = Area_combat_statuses who in
          List.iter (fun e -> append (St_entity e) cs_area) p.combat_statuses;
          List.iter
            (fun (ch : character_state) ->
              if get_var_or_zero "alive" (St_character ch) = 1 then (
                let area = Area_characters { who; character_id = ch.id } in
                append (St_character ch) area;
                List.iter (fun e -> append (St_entity e) area) ch.entities))
            standby
      | [] ->
          let cs_area = Area_combat_statuses who in
          List.iter (fun e -> append (St_entity e) cs_area) p.combat_statuses);
      let sum_area = Area_summons who in
      List.iter (fun e -> append (St_entity e) sum_area) p.summons;
      let sup_area = Area_supports who in
      List.iter (fun e -> append (St_entity e) sup_area) p.supports;
      List.iter
        (fun (card : entity_state) ->
          let area = Area_hands { who; card_id = card.id } in
          append (St_entity card) area;
          List.iter (fun a -> append (St_attachment a) area) card.attachments)
        p.hands;
      List.iter
        (fun (card : entity_state) ->
          let area = Area_pile { who; card_id = card.id } in
          append (St_entity card) area;
          List.iter (fun a -> append (St_attachment a) area) card.attachments)
        (List.rev p.pile);
      if incl_removed then
        let rem_area = Area_removed_entities who in
        List.iter (fun st -> append st rem_area) p.removed_entities)
    turn_order;
  List.rev !acc

let get_all_entities ?(incl_removed = false) (state : game_state) :
    any_state list =
  get_all_entities_with_area ~incl_removed state |> List.map fst

let get_all_characters (state : game_state) : character_state list =
  if state.config.host_related_execution then
    let h = state.config.host_who in
    (get_player state h).characters
    @ (get_player state (Player_id.flip h)).characters
  else
    get_all_entities state
    |> List.filter_map (function St_character ch -> Some ch | _ -> None)

let get_entity_area (state : game_state) (id : int) : entity_area =
  let check_player (p : player_state) : entity_area option =
    let in_chars =
      List.find_map
        (fun (ch : character_state) ->
          if
            ch.id = id
            || List.exists (fun (e : entity_state) -> e.id = id) ch.entities
          then Some (Area_characters { who = p.who; character_id = ch.id })
          else None)
        p.characters
    in
    match in_chars with
    | Some _ -> in_chars
    | None -> (
        let in_list mk es =
          List.find_map
            (fun (e : entity_state) ->
              if
                e.id = id
                || List.exists
                     (fun (a : attachment_state) -> a.id = id)
                     e.attachments
              then Some (mk e.id)
              else None)
            es
        in
        match
          in_list (fun _ -> Area_combat_statuses p.who) p.combat_statuses
        with
        | Some _ as r -> r
        | None -> (
            match in_list (fun _ -> Area_summons p.who) p.summons with
            | Some _ as r -> r
            | None -> (
                match in_list (fun _ -> Area_supports p.who) p.supports with
                | Some _ as r -> r
                | None -> (
                    match
                      in_list
                        (fun card_id -> Area_hands { who = p.who; card_id })
                        p.hands
                    with
                    | Some _ as r -> r
                    | None -> (
                        match
                          in_list
                            (fun card_id -> Area_pile { who = p.who; card_id })
                            p.pile
                        with
                        | Some _ as r -> r
                        | None ->
                            if
                              List.exists
                                (fun st ->
                                  any_id st = id
                                  ||
                                  match st with
                                  | St_entity e ->
                                      List.exists
                                        (fun (a : attachment_state) ->
                                          a.id = id)
                                        e.attachments
                                  | _ -> false)
                                p.removed_entities
                            then Some (Area_removed_entities p.who)
                            else None)))))
  in
  let p0, p1 = state.players in
  match check_player p0 with
  | Some a -> a
  | None -> (
      match check_player p1 with
      | Some a -> a
      | None -> raise (Error.Entity_not_found_error id))

let all_entities_at_area (state : game_state) (area : entity_area) :
    any_state list =
  let p = get_player state (area_who area) in
  match area with
  | Area_characters { character_id; _ } -> (
      match
        List.find_opt
          (fun (ch : character_state) -> ch.id = character_id)
          p.characters
      with
      | None -> raise (Error.Entity_not_found_error character_id)
      | Some ch ->
          St_character ch :: List.map (fun e -> St_entity e) ch.entities)
  | Area_hands { card_id; _ } -> (
      match
        List.find_opt (fun (c : entity_state) -> c.id = card_id) p.hands
      with
      | None -> raise (Error.Entity_not_found_error card_id)
      | Some card ->
          St_entity card :: List.map (fun a -> St_attachment a) card.attachments
      )
  | Area_pile { card_id; _ } -> (
      match List.find_opt (fun (c : entity_state) -> c.id = card_id) p.pile with
      | None -> raise (Error.Entity_not_found_error card_id)
      | Some card ->
          St_entity card :: List.map (fun a -> St_attachment a) card.attachments
      )
  | Area_combat_statuses _ -> List.map (fun e -> St_entity e) p.combat_statuses
  | Area_summons _ -> List.map (fun e -> St_entity e) p.summons
  | Area_supports _ -> List.map (fun e -> St_entity e) p.supports
  | Area_removed_entities _ -> p.removed_entities

let remove_from_list pred lst =
  let rec loop acc = function
    | [] -> None
    | x :: xs ->
        if pred x then Some (x, List.rev_append acc xs) else loop (x :: acc) xs
  in
  loop [] lst

let remove_entity (state : game_state) (id : int) : game_state * any_state =
  let try_player (p : player_state) : (player_state * any_state) option =
    (* Check character entities *)
    let rec try_chars acc = function
      | [] -> None
      | (ch : character_state) :: rest -> (
          match
            remove_from_list (fun (e : entity_state) -> e.id = id) ch.entities
          with
          | Some (removed, entities') ->
              let ch' = { ch with entities = entities' } in
              let p' =
                { p with characters = List.rev_append acc (ch' :: rest) }
              in
              Some (p', St_entity removed)
          | None -> try_chars (ch :: acc) rest)
    in
    match try_chars [] p.characters with
    | Some _ as r -> r
    | None -> (
        match
          remove_from_list
            (fun (e : entity_state) -> e.id = id)
            p.combat_statuses
        with
        | Some (removed, cs') ->
            Some ({ p with combat_statuses = cs' }, St_entity removed)
        | None -> (
            match
              remove_from_list (fun (e : entity_state) -> e.id = id) p.summons
            with
            | Some (removed, sum') ->
                Some ({ p with summons = sum' }, St_entity removed)
            | None -> (
                match
                  remove_from_list
                    (fun (e : entity_state) -> e.id = id)
                    p.supports
                with
                | Some (removed, sup') ->
                    Some ({ p with supports = sup' }, St_entity removed)
                | None -> (
                    let rec try_cards acc = function
                      | [] -> None
                      | (card : entity_state) :: rest -> (
                          if card.id = id then
                            Some (St_entity card, List.rev_append acc rest)
                          else
                            match
                              remove_from_list
                                (fun (a : attachment_state) -> a.id = id)
                                card.attachments
                            with
                            | Some (att, atts') ->
                                let card' = { card with attachments = atts' } in
                                Some
                                  ( St_attachment att,
                                    List.rev_append acc (card' :: rest) )
                            | None -> try_cards (card :: acc) rest)
                    in
                    match try_cards [] p.hands with
                    | Some (removed, hands') ->
                        Some ({ p with hands = hands' }, removed)
                    | None -> (
                        match try_cards [] p.pile with
                        | Some (removed, pile') ->
                            Some ({ p with pile = pile' }, removed)
                        | None -> None)))))
  in
  let p0, p1 = state.players in
  match try_player p0 with
  | Some (p0', removed) -> ({ state with players = (p0', p1) }, removed)
  | None -> (
      match try_player p1 with
      | Some (p1', removed) -> ({ state with players = (p0, p1') }, removed)
      | None -> raise (Error.Entity_not_found_error id))

let initiative_skills_of_player ?(includes_hidden = false) (p : player_state) :
    (any_state * skill_definition) list =
  match get_active_character_opt p with
  | None -> []
  | Some active_ch ->
      let filter_init (sk : skill_definition) =
        match (sk.trigger_on, sk.skill_type, sk.initiative_config) with
        | Trigger_initiative, st, Some cfg ->
            st <> Some Play_card && (includes_hidden || not cfg.hidden)
        | _ -> false
      in
      let from_entities =
        List.concat_map
          (fun (e : entity_state) ->
            e.definition.skills |> List.filter filter_init
            |> List.map (fun sk -> (St_entity e, sk)))
          active_ch.entities
      in
      let from_char =
        active_ch.definition.skills |> List.filter filter_init
        |> List.map (fun sk -> (St_character active_ch, sk))
      in
      from_entities @ from_char

let all_skills (state : game_state) (trigger_on : event_name) :
    (any_state * skill_definition) list =
  let matches (sk : skill_definition) = sk.trigger_on = trigger_on in
  let from_ext =
    let p = get_player state state.current_turn in
    match get_active_character_opt p with
    | None -> []
    | Some active_ch ->
        List.concat_map
          (fun (ext : extension_state) ->
            ext.definition.skills |> List.filter matches
            |> List.map (fun sk -> (St_character active_ch, sk)))
          state.extensions
  in
  let entities =
    if trigger_on = Trigger_queued Ev_on_battle_begin then
      get_all_characters state |> List.map (fun c -> St_character c)
    else get_all_entities state
  in
  let from_entities =
    List.concat_map
      (fun st ->
        any_skills st |> List.filter matches |> List.map (fun sk -> (st, sk)))
      entities
  in
  from_ext @ from_entities

let is_character_initiative_skill ?(allow_technique = false) (sk : skill_info) :
    bool =
  match (sk.definition.trigger_on, sk.definition.skill_type) with
  | Trigger_initiative, Some (Common Normal)
  | Trigger_initiative, Some (Common Elemental)
  | Trigger_initiative, Some (Common Burst) ->
      true
  | Trigger_initiative, Some (Common Technique) -> allow_technique
  | _ -> false

let is_skill_disabled (ch : character_state) : bool =
  List.exists
    (fun (e : entity_state) -> List.mem Tags.Disable_skill e.definition.tags)
    ch.entities

let should_enter_override (exists : entity_state list)
    (incoming : entity_definition) : entity_state option =
  match incoming.entity_type with
  | Support -> None
  | _ ->
      List.find_opt
        (fun (et : entity_state) -> et.definition.id = incoming.id)
        exists

let get_inserted_state_variables ~(state : game_state)
    ~(old_vars : variables option)
    ~(var_configs : Tags.variable_config StrMap.t) ~(incoming_vars : variables)
    ~(modify_overridden_only : bool) : variables =
  match old_vars with
  | None ->
      StrMap.mapi
        (fun name (cfg : Tags.variable_config) ->
          let v =
            Option.value ~default:cfg.initial_value
              (StrMap.find_opt name incoming_vars)
          in
          Tags.clamp_variable v cfg)
        var_configs
  | Some prev ->
      StrMap.fold
        (fun name (cfg : Tags.variable_config) acc ->
          if modify_overridden_only && not (StrMap.mem name incoming_vars) then
            acc
          else
            let init_val =
              Option.value ~default:cfg.initial_value
                (StrMap.find_opt name incoming_vars)
            in
            let old_val = Option.value ~default:0 (StrMap.find_opt name prev) in
            let next_opt =
              match cfg.recreate_behavior with
              | Default -> (
                  match state.version_behavior.default_recreate_behavior with
                  | Recreate_overwrite -> Some init_val
                  | Recreate_take_max -> Some (max init_val old_val))
              | Keep -> None
              | Overwrite -> Some init_val
              | Take_max -> Some (max init_val old_val)
              | Append { append_limit; append_value } ->
                  if old_val > append_limit then None
                  else
                    let av =
                      Option.value ~default:append_value
                        (StrMap.find_opt name incoming_vars)
                    in
                    Some (min (av + old_val) append_limit)
            in
            match next_opt with
            | None -> acc
            | Some v -> StrMap.add name (Tags.clamp_variable v cfg) acc)
        var_configs StrMap.empty

let is_charged_plunging ?(plunging_status = Plunging_eligible)
    (skill : skill_definition) (player : player_state) : bool * bool =
  match skill.initiative_config with
  | None -> (false, false)
  | Some cfg -> (
      let charged = cfg.always_charged in
      let plunging = cfg.always_plunging in
      match skill.skill_type with
      | Some (Common Normal) ->
          let active_ch =
            List.nth player.characters (get_active_character_index player)
          in
          let as_plunging =
            List.exists
              (fun (et : entity_state) ->
                List.mem Tags.Normal_as_plunging et.definition.tags)
              active_ch.entities
          in
          ( charged || player.can_charged,
            plunging || player.plunging_status = plunging_status || as_plunging
          )
      | _ -> (charged, plunging))

let play_skill_of_card (def : entity_definition) : skill_definition option =
  List.find_opt
    (fun (sk : skill_definition) -> sk.skill_type = Some Play_card)
    def.skills

let cost_of_card (def : entity_definition) : Dice_req.t =
  match play_skill_of_card def with
  | Some { initiative_config = Some cfg; _ } -> cfg.required_cost
  | _ -> Dice_req.empty

let original_dice_cost_size_of_card (def : entity_definition) : int =
  match play_skill_of_card def with
  | Some { initiative_config = Some cfg; _ } -> cfg.computed_dice_cost_size
  | _ -> 0

let element_of_character (ch : character_definition) : Dice_type.t option =
  List.find_map
    (function Tags.Element e -> Some (Tags.element_tag_to_dice e) | _ -> None)
    ch.tags

let player_useful_dice (p : player_state) : DiceSet.t =
  p.characters
  |> List.filter (fun (ch : character_state) ->
      get_var_or_zero "alive" (St_character ch) = 1)
  |> List.filter_map (fun (ch : character_state) ->
      element_of_character ch.definition)
  |> DiceSet.of_list

let count_dice (dice : Dice_type.t list) : int CCMap.Make(Dice_type).t =
  let module M = CCMap.Make (Dice_type) in
  List.fold_left
    (fun acc d ->
      M.update d (function None -> Some 1 | Some c -> Some (c + 1)) acc)
    M.empty dice

let sort_dice (p : player_state) (dice : Dice_type.t list) : Dice_type.t list =
  let module M = CCMap.Make (Dice_type) in
  let useful = player_useful_dice p in
  let counts = count_dice dice in
  Nerd_utils.to_sorted_by dice (fun d ->
      [
        (if Dice_type.equal d Dice_type.Omni then -1. else 0.);
        (if DiceSet.mem d useful then -1. else 0.);
        float_of_int (-M.find d counts);
        float_of_int (Dice.dice_index d);
      ])

let compute_convert_dice (p : player_state) (target : Dice_type.t)
    (count : [ `Count of int | `All ]) : Dice_type.t list =
  let module M = CCMap.Make (Dice_type) in
  let is_protected d =
    Dice_type.equal d Dice_type.Omni || Dice_type.equal d target
  in
  let protect_dice, remaining = List.partition is_protected p.dice in
  let useful = player_useful_dice p in
  let counts = count_dice remaining in
  let sorted_rem =
    Nerd_utils.to_sorted_by remaining (fun d ->
        [
          (if DiceSet.mem d useful then 1. else 0.);
          float_of_int (M.find d counts);
          float_of_int (Dice.dice_index d);
        ])
  in
  let n =
    match count with
    | `All -> List.length sorted_rem
    | `Count c -> min c (List.length sorted_rem)
  in
  let old_dice = CCList.drop n sorted_rem in
  let new_dice = List.init n (fun _ -> target) in
  sort_dice p (protect_dice @ old_dice @ new_dice)

type modified_hand_card_info = {
  required_cost : Dice_req.t;
  should_fast : bool;
  disable_tuning : bool;
  will_be_effectless : bool;
  tuned_to_type : Dice_type.t option;
}

let apply_attachment_modifications (state : game_state) (card : entity_state) :
    modified_hand_card_info =
  let area = get_entity_area state card.id in
  let who = area_who area in
  let play_skill = play_skill_of_card card.definition in
  let init_cost =
    match play_skill with
    | Some { initiative_config = Some cfg; _ } -> cfg.required_cost
    | _ -> Dice_req.empty
  in
  let should_fast =
    match play_skill with
    | Some { initiative_config = Some cfg; _ } -> cfg.should_fast
    | _ -> false
  in
  let disable_tuning = ref card.definition.disable_tuning in
  let player = get_player state who in
  let will_be_effectless =
    ref
      (card.definition.entity_type = Tags.Event_card
      && List.exists
           (fun (st : entity_state) ->
             List.mem Tags.Event_effectless st.definition.tags)
           player.combat_statuses)
  in
  let tuned_to_type = ref None in
  let changed_cost_type = ref None in
  let costs = ref init_cost in
  let mods =
    List.concat_map
      (fun (att : attachment_state) ->
        att.definition.modifications state att.id)
      card.attachments
  in
  List.iter
    (function
      | Increase_card_cost v ->
          costs := Dice_req.append_cost !costs modify_action_priority v
      | Decrease_card_cost v ->
          costs := Dice_req.deduct_cost !costs modify_action_priority v
      | Change_card_cost_type ty -> changed_cost_type := Some ty
      | Change_card_tuning_target dt -> tuned_to_type := Some dt
      | Disable_card_tuning -> disable_tuning := true
      | Make_effectless -> will_be_effectless := true)
    mods;
  (match !changed_cost_type with
  | None -> ()
  | Some ty ->
      let dice_size = Dice_req.dice_cost_size !costs in
      let energy_cost = Dice_req.get_or_zero Dice_req_type.Energy !costs in
      let legend_cost = Dice_req.get_or_zero Dice_req_type.Legend !costs in
      let m = ref (Dice_req.of_list_raw [ (ty, dice_size) ]) in
      if energy_cost > 0 then
        m := Dice_req.set Dice_req_type.Energy energy_cost !m;
      if legend_cost > 0 then
        m := Dice_req.set Dice_req_type.Legend legend_cost !m;
      costs := !m);
  {
    required_cost = Dice_req.normalize !costs;
    should_fast;
    disable_tuning = !disable_tuning;
    will_be_effectless = !will_be_effectless;
    tuned_to_type = !tuned_to_type;
  }

let dice_cost_size_of_card (state : game_state) (card : entity_state) : int =
  if
    (not state.version_behavior.dice_cost_apply_attachments)
    || card.attachments = []
  then original_dice_cost_size_of_card card.definition
  else
    let { required_cost; _ } = apply_attachment_modifications state card in
    Dice_req.dice_cost_size required_cost

let apply_auto_selected_dice_to_action (action_info : action_info)
    (player : player_state) ~(allow_tuning_any_dice : bool) : action_info =
  if action_info.validity <> Action_validity.Valid then action_info
  else
    let active_ch =
      List.nth player.characters (get_active_character_index player)
    in
    let target_ch_def =
      match action_info.base with
      | Act_switch_active s -> s.to_char.definition
      | _ -> active_ch.definition
    in
    let target_dice =
      match element_of_character target_ch_def with
      | Some dt -> DiceSet.singleton dt
      | None -> DiceSet.empty
    in
    let useful_dice = player_useful_dice player in
    let disallow_dice =
      match action_info.base with
      | Act_elemental_tuning t when not allow_tuning_any_dice ->
          DiceSet.of_list [ t.result; Dice_type.Omni ]
      | _ -> DiceSet.empty
    in
    let chosen =
      Dice.choose_dice_value ~required:action_info.cost ~dice:player.dice
        ~useful_dice ~target_dice ~disallow_dice
    in
    if not (Dice.check_dice ~required:action_info.cost chosen) then
      { action_info with validity = Action_validity.NoDice }
    else
      let energy = get_var_or_zero "energy" (St_character active_ch) in
      let req_energy =
        Dice_req.get_or_zero Dice_req_type.Energy action_info.cost
      in
      if energy < req_energy then
        { action_info with validity = Action_validity.NoEnergy }
      else
        let req_legend =
          Dice_req.get_or_zero Dice_req_type.Legend action_info.cost
        in
        if player.legend_used && req_legend > 0 then
          { action_info with validity = Action_validity.NoLegend }
        else { action_info with auto_selected_dice = chosen }
