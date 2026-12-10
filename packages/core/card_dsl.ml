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

(* Derived from upstream Genius Invokation TCG card DSL:
   https://github.com/piovium/genius-invokation *)

open Nerd_typings
open Common_enums
open Core_types

let official_since (v : Version.t) : Version.version_info =
  Version.Official { predicate = Since; version = v }

let default_version = official_since Version.V3_3_0

let var ?(force_overwrite = false) ?(lower = Tags.default_variable_lower_bound)
    ?(upper = Tags.default_variable_upper_bound) initial_value :
    Tags.variable_config =
  {
    initial_value;
    lower_bound = lower;
    upper_bound = upper;
    recreate_behavior = (if force_overwrite then Overwrite else Default);
  }

let usage_var ?(max_append = Tags.default_variable_upper_bound)
    ?(accumulate = false) initial : Tags.variable_config =
  {
    initial_value = initial;
    lower_bound = 0;
    upper_bound = max_append;
    recreate_behavior =
      (if accumulate then
         Tags.Append { append_limit = max_append; append_value = initial }
       else Default);
  }

let var_map pairs : Tags.variable_config StrMap.t =
  List.fold_left (fun m (k, v) -> StrMap.add k v m) StrMap.empty pairs

let make_character_entry ~id ?(version = default_version) ?(health = 10)
    ?(energy = 2) ~tags ~skill_ids ?associated_nightsouls_blessing_id
    ?(enabled_lunar_reactions = []) ?special_energy () :
    Registry.character_entry =
  {
    id;
    version;
    tags;
    var_configs =
      var_map
        [
          ("health", var health);
          ("maxHealth", var health);
          ("energy", var 0);
          ("maxEnergy", var energy);
          ("alive", var 1);
          ("aura", var 0);
        ];
    skill_ids;
    associated_nightsouls_blessing_id;
    enabled_lunar_reactions;
    special_energy;
  }

let targets_of (c : Skill_context.t) : any_state list =
  match c.event_arg with Arg_initiative i -> i.targets | _ -> []

let target_chars (c : Skill_context.t) : character_state list =
  List.filter_map
    (function St_character ch -> Some ch | _ -> None)
    (targets_of c)

let target_char_opt (c : Skill_context.t) : character_state option =
  match target_chars c with x :: _ -> Some x | [] -> None

let query_char_by_id (who : Query_ast.who_spec) (char_id : int) :
    Query_ast.query =
  let open Query_ast.Dsl in
  let base = empty_builder |> character |> id char_id in
  let b = match who with My -> base |> my | Opp -> base |> opp in
  q b

let make_initiative_skill ~id ~owner_type ?skill_type ?(cost = Dice_req.empty)
    ?get_target ?(gain_energy = true) ?(should_fast = false)
    ?(always_charged = false) ?(always_plunging = false) ?(hidden = false)
    ?(omit_events = false) ?filter (action : Skill_context.t -> unit) :
    skill_definition =
  let cost = Dice_req.normalize cost in
  let get_target_fn =
    match get_target with
    | Some gt -> gt
    | None -> fun _ _ -> [ { targets = [] } ]
  in
  let filter_fn =
    match filter with
    | Some f ->
        fun ops info arg ->
          let c = Skill_context.create ops info arg in
          f c
    | None -> fun _ _ _ -> true
  in
  {
    id;
    owner_type;
    skill_type;
    trigger_on = Trigger_initiative;
    initiative_config =
      Some
        {
          required_cost = cost;
          computed_cost_size = Dice_req.dice_cost_size cost;
          computed_dice_cost_size = Dice_req.dice_cost_size cost;
          get_target = get_target_fn;
          gain_energy;
          should_fast;
          always_charged;
          always_plunging;
          hidden;
          omit_events;
        };
    usage_per_round_var_name = None;
    action =
      (fun ops info arg ->
        let c = Skill_context.create ops info arg in
        action c);
    filter = filter_fn;
  }

let make_triggered_skill ~id ~owner_type ~trigger_on
    ?(listen = Skill_context.Listen_same_area)
    ?(listen_damage_side : [ `Auto | `Attacker | `Defender ] = `Auto)
    ?(allow_removed = false) ?(allow_hands = false) ?(allow_pile = false)
    ?(bypass_defeated = false) ?(usage_var : string option)
    ?usage_per_round_var_name ?(extra : (Skill_context.t -> bool) option)
    (action : Skill_context.t -> unit) : skill_definition =
  let effective_usage_var =
    match usage_var with
    | Some _ -> usage_var
    | None -> usage_per_round_var_name
  in
  {
    id;
    owner_type;
    skill_type = None;
    trigger_on;
    initiative_config = None;
    usage_per_round_var_name;
    action =
      (fun ops info arg ->
        let c = Skill_context.create ops info arg in
        action c);
    filter =
      Skill_context.make_triggered_filter ~listen ~listen_damage_side
        ~allow_removed ~allow_hands ~allow_pile ~bypass_defeated
        ?usage_var:effective_usage_var ?extra ();
  }

let empty_entity_def ~id ~entity_type ?(version = default_version)
    ?(obtainable = false) ?visible_var_name ?(tags = []) ?hint_text
    ?(disable_tuning = false) ?(var_configs = StrMap.empty)
    ?(dispose_when_usage_is_zero = false) ?(dispose_on_master_defeated = false)
    ?conflict_with ?(skills = []) ?(description_dictionary = []) () :
    entity_definition =
  {
    id;
    entity_type;
    version;
    obtainable;
    visible_var_name;
    tags;
    hint_text;
    disable_tuning;
    var_configs;
    dispose_when_usage_is_zero;
    dispose_on_master_defeated;
    conflict_with;
    skills;
    description_dictionary;
  }

let with_var name cfg (def : entity_definition) : entity_definition =
  { def with var_configs = StrMap.add name cfg def.var_configs }

let with_usage ?(accumulate = false)
    ?(max_append = Tags.default_variable_upper_bound) initial
    (def : entity_definition) : entity_definition =
  {
    def with
    var_configs =
      StrMap.add "usage"
        (usage_var ~accumulate ~max_append initial)
        def.var_configs;
    dispose_when_usage_is_zero = true;
    visible_var_name =
      (match def.visible_var_name with
      | None -> Some "usage"
      | Some _ as v -> v);
  }

let with_one_duration (def : entity_definition) : entity_definition =
  let sk =
    make_triggered_skill
      ~id:((def.id * 100) + 91)
      ~owner_type:(Owner_entity def.entity_type)
      ~trigger_on:(Trigger_queued Ev_on_round_end) ~listen:Listen_all
      (fun c -> Skill_context.dispose_self c ())
  in
  { def with skills = def.skills @ [ sk ] }

let with_duration n (def : entity_definition) : entity_definition =
  let sk =
    make_triggered_skill
      ~id:((def.id * 100) + 92)
      ~owner_type:(Owner_entity def.entity_type)
      ~trigger_on:(Trigger_queued Ev_on_round_end) ~listen:Listen_all
      (fun c ->
        let cur = Skill_context.self_var c "duration" in
        if cur <= 1 then Skill_context.dispose_self c ()
        else
          Skill_context.set_var c ~direction:Dir_decrease
            (Skill_context.self_id c) "duration" (cur - 1))
  in
  {
    def with
    var_configs =
      StrMap.add "duration" (var ~force_overwrite:true n) def.var_configs;
    visible_var_name =
      (match def.visible_var_name with
      | None -> Some "duration"
      | Some _ as v -> v);
    skills = def.skills @ [ sk ];
  }

let with_hint (dmg_type : Damage_type.t) (value : int) (def : entity_definition)
    : entity_definition =
  {
    def with
    var_configs =
      def.var_configs
      |> StrMap.add "hintIcon" (var (Damage_type.to_int dmg_type))
      |> StrMap.add "hintValue" (var value);
  }

let with_shield ?(initial = 1) ~(max_shield : int) (def : entity_definition) :
    entity_definition =
  let sk =
    make_triggered_skill
      ~id:((def.id * 100) + 93)
      ~owner_type:(Owner_entity def.entity_type)
      ~trigger_on:(Trigger_inline Ev_modify_damage_3) ~listen:Listen_same_area
      ~listen_damage_side:`Defender ~usage_var:"usage"
      (fun c ->
        match c.event_arg with
        | Arg_modify_damage md ->
            let info = eval_damage_info md in
            if info.value > 0 then
              let cur = Skill_context.self_var c "usage" in
              let absorb = min cur info.value in
              if absorb > 0 then (
                md.md_decreased <- md.md_decreased + absorb;
                Skill_context.consume_usage c ~count:absorb ())
        | _ -> ())
  in
  let tags =
    if List.mem Tags.Shield def.tags then def.tags else Tags.Shield :: def.tags
  in
  let def = with_usage ~accumulate:true ~max_append:max_shield initial def in
  { def with tags; skills = def.skills @ [ sk ] }

let add_skill (sk : skill_definition) (def : entity_definition) :
    entity_definition =
  { def with skills = def.skills @ [ sk ] }

let add_tags new_tags (def : entity_definition) : entity_definition =
  { def with tags = def.tags @ new_tags }

let define_status ~id ?(version = default_version) ?(tags = []) ?(skills = [])
    () : entity_definition =
  empty_entity_def ~id ~entity_type:Tags.Status ~version ~tags
    ~dispose_on_master_defeated:true ~skills ()

let define_combat_status ~id ?(version = default_version) ?(tags = [])
    ?(skills = []) () : entity_definition =
  empty_entity_def ~id ~entity_type:Tags.Combat_status ~version ~tags ~skills ()

let define_summon ~id ?(version = default_version) ?(tags = []) ?conflict_with
    ?(skills = []) () : entity_definition =
  empty_entity_def ~id ~entity_type:Tags.Summon ~version ~tags ?conflict_with
    ~skills ()

let define_event_card ~id ?(version = default_version) ?(cost = Dice_req.empty)
    ?(tags = []) ?(should_fast = true) ?get_target ?filter action :
    entity_definition =
  let init_sk =
    make_initiative_skill
      ~id:((id * 10) + 1)
      ~owner_type:(Owner_entity Tags.Event_card) ~skill_type:Play_card ~cost
      ~should_fast ?get_target ?filter ~gain_energy:false
      (fun c ->
        Skill_context.dispose_self c ~reason:Remove_event_card_played ();
        action c)
  in
  empty_entity_def ~id ~entity_type:Tags.Event_card ~version ~obtainable:true
    ~tags ~skills:[ init_sk ] ()

let satiated_id = 303300

let define_food_card ~id ?(version = default_version) ?(cost = Dice_req.empty)
    ?(tags = []) ?(injured_only = false)
    (action : Skill_context.t -> character_state -> unit) : entity_definition =
  let get_target ops info =
    let state = ops.get_state () in
    let who = area_who (ops.get_entity_area (any_id info.caller)) in
    let p = get_player state who in
    List.filter_map
      (fun (ch : character_state) ->
        let alive = get_var_or_zero "alive" (St_character ch) = 1 in
        let satiated =
          List.exists
            (fun (e : entity_state) -> e.definition.id = satiated_id)
            ch.entities
        in
        let injured_ok =
          (not injured_only)
          || get_var_or_zero "health" (St_character ch)
             < get_var_or_zero "maxHealth" (St_character ch)
        in
        if alive && (not satiated) && injured_ok then
          Some { targets = [ St_character ch ] }
        else None)
      p.characters
  in
  define_event_card ~id ~version ~cost ~tags:(Tags.Food :: tags)
    ~should_fast:true ~get_target (fun c ->
      match target_char_opt c with
      | None -> ()
      | Some ch ->
          ignore
            (Skill_context.character_status c satiated_id
               (query_char_by_id My ch.id));
          action c (Skill_context.latest_char c ch.id))

let define_support_card ~id ?(version = default_version)
    ?(cost = Dice_req.empty) ?(tags = []) ?(skills = []) () : entity_definition
    =
  let get_target ops info =
    let state = ops.get_state () in
    let who = area_who (ops.get_entity_area (any_id info.caller)) in
    let p = get_player state who in
    if List.length p.supports >= state.config.max_supports_count then
      List.map (fun s -> { targets = [ St_entity s ] }) p.supports
    else [ { targets = [] } ]
  in
  let init_sk =
    make_initiative_skill
      ~id:((id * 10) + 1)
      ~owner_type:(Owner_entity Tags.Support) ~skill_type:Play_card ~cost
      ~should_fast:true ~get_target ~gain_energy:false
      (fun c ->
        List.iter
          (function
            | St_entity old_sup ->
                Skill_context.dispose c ~reason:Remove_target_of_support_played
                  old_sup.id
            | _ -> ())
          (targets_of c);
        match Skill_context.self_latest c with
        | St_entity self_ent ->
            ignore
              (c.ops.insert_entity_on_stage (Existing_entity self_ent)
                 (Area_supports (Skill_context.self_who c))
                 c.skill_info
                 {
                   default_insert_entity_options with
                   move_reason = Some Move_create_support;
                 })
        | _ -> ())
  in
  empty_entity_def ~id ~entity_type:Tags.Support ~version ~obtainable:true ~tags
    ~skills:(init_sk :: skills) ()

let equipment_slot_of_tags (tags : Tags.entity_tag list) :
    Tags.entity_tag option =
  if List.mem Tags.Weapon_equip tags then Some Tags.Weapon_equip
  else if List.mem Tags.Artifact tags then Some Tags.Artifact
  else if List.mem Tags.Talent tags then Some Tags.Talent
  else if List.mem Tags.Technique tags then Some Tags.Technique
  else None

let define_weapon_card ~id ?(version = default_version) ?(cost = Dice_req.empty)
    ~(weapon : Tags.weapon_tag) ?(tags = []) ?(skills = []) () :
    entity_definition =
  let weapon_sub_tag =
    match weapon with
    | Sword -> Tags.Weapon_sword
    | Claymore -> Tags.Weapon_claymore
    | Pole -> Tags.Weapon_pole
    | Catalyst -> Tags.Weapon_catalyst
    | Bow -> Tags.Weapon_bow
    | Other_weapon -> Tags.Weapon_equip
  in
  let get_target ops info =
    let state = ops.get_state () in
    let who = area_who (ops.get_entity_area (any_id info.caller)) in
    let p = get_player state who in
    List.filter_map
      (fun (ch : character_state) ->
        if
          get_var_or_zero "alive" (St_character ch) = 1
          && List.mem (Tags.Weapon weapon) ch.definition.tags
        then Some { targets = [ St_character ch ] }
        else None)
      p.characters
  in
  let all_tags =
    if weapon_sub_tag = Tags.Weapon_equip then Tags.Weapon_equip :: tags
    else Tags.Weapon_equip :: weapon_sub_tag :: tags
  in
  let init_sk =
    make_initiative_skill
      ~id:((id * 10) + 1)
      ~owner_type:(Owner_entity Tags.Equipment) ~skill_type:Play_card ~cost
      ~should_fast:true ~get_target ~gain_energy:false
      (fun c ->
        match target_char_opt c with
        | None -> ()
        | Some ch -> (
            let ch_latest = Skill_context.latest_char c ch.id in
            List.iter
              (fun (eq : entity_state) ->
                if
                  eq.definition.entity_type = Tags.Equipment
                  && List.mem Tags.Weapon_equip eq.definition.tags
                then
                  Skill_context.dispose c ~reason:Remove_equipment_replaced
                    eq.id)
              ch_latest.entities;
            match Skill_context.self_latest c with
            | St_entity self_ent ->
                ignore
                  (c.ops.insert_entity_on_stage (Existing_entity self_ent)
                     (Area_characters
                        { who = Skill_context.self_who c; character_id = ch.id })
                     c.skill_info
                     {
                       default_insert_entity_options with
                       move_reason = Some Move_equip;
                     })
            | _ -> ()))
  in
  empty_entity_def ~id ~entity_type:Tags.Equipment ~version ~obtainable:true
    ~dispose_on_master_defeated:true ~tags:all_tags ~skills:(init_sk :: skills)
    ()
