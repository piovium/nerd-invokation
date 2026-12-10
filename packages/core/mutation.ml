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

let insert_at (idx_opt : int option) (x : 'a) (lst : 'a list) : 'a list =
  match idx_opt with
  | Some idx when idx >= 0 && idx <= List.length lst ->
      CCList.take idx lst @ (x :: CCList.drop idx lst)
  | _ -> lst @ [ x ]

let map_entity_in_state (state : game_state) (id : int)
    (f_char : character_state -> character_state)
    (f_entity : entity_state -> entity_state)
    (f_att : attachment_state -> attachment_state) : game_state =
  let update_entity (e : entity_state) =
    if e.id = id then f_entity e
    else
      let atts' =
        List.map
          (fun (a : attachment_state) -> if a.id = id then f_att a else a)
          e.attachments
      in
      { e with attachments = atts' }
  in
  let update_player (p : player_state) =
    {
      p with
      characters =
        List.map
          (fun (ch : character_state) ->
            if ch.id = id then f_char ch
            else { ch with entities = List.map update_entity ch.entities })
          p.characters;
      combat_statuses = List.map update_entity p.combat_statuses;
      summons = List.map update_entity p.summons;
      supports = List.map update_entity p.supports;
      hands = List.map update_entity p.hands;
      pile = List.map update_entity p.pile;
    }
  in
  let p0, p1 = state.players in
  { state with players = (update_player p0, update_player p1) }

let set_player_flag (p : player_state) (flag : player_flag) (v : bool) :
    player_state =
  match flag with
  | Flag_declared_end -> { p with declared_end = v }
  | Flag_has_defeated -> { p with has_defeated = v }
  | Flag_can_charged -> { p with can_charged = v }
  | Flag_legend_used -> { p with legend_used = v }
  | Flag_skip_next_turn -> { p with skip_next_turn = v }
  | Flag_defeated_switching -> { p with defeated_switching = v }

let apply_mutation (state : game_state) (m : mutation) : game_state =
  match m with
  | Step_random r ->
      let next = Random.next_random state.iterators.random in
      r.out_value <- next;
      { state with iterators = { state.iterators with random = next } }
  | Step_id r ->
      let cur = state.iterators.id in
      r.out_value <- cur;
      { state with iterators = { state.iterators with id = cur - 1 } }
  | Change_phase c ->
      c.out_has_change <- state.phase <> c.new_phase;
      { state with prev_phase = Some state.phase; phase = c.new_phase }
  | Step_round -> { state with round_number = state.round_number + 1 }
  | Switch_turn ->
      { state with current_turn = Player_id.flip state.current_turn }
  | Set_winner w -> { state with winner = Some w }
  | Switch_active { who; value } ->
      let p = get_player state who in
      with_player state who { p with active_character_id = value.id }
  | Swap_character_position { who; c0; c1 } ->
      let p = get_player state who in
      let chars = Array.of_list p.characters in
      let find_idx id =
        let rec loop i =
          if i >= Array.length chars then
            raise
              (Error.Core_internal_error
                 (Printf.sprintf "Character not found in player %d"
                    (Player_id.to_int who)))
          else if chars.(i).id = id then i
          else loop (i + 1)
        in
        loop 0
      in
      let i0 = find_idx c0.id in
      let i1 = find_idx c1.id in
      let tmp = chars.(i0) in
      chars.(i0) <- chars.(i1);
      chars.(i1) <- tmp;
      with_player state who { p with characters = Array.to_list chars }
  | Create_character cc ->
      let id, iterators =
        if cc.value.id = 0 then
          ( state.iterators.id,
            { state.iterators with id = state.iterators.id - 1 } )
        else (cc.value.id, state.iterators)
      in
      let ch = { cc.value with id } in
      cc.value <- ch;
      let p = get_player state cc.who in
      let state' =
        with_player state cc.who { p with characters = p.characters @ [ ch ] }
      in
      { state' with iterators }
  | Create_entity ce -> (
      let id, iterators =
        if ce.value.id = 0 then
          ( state.iterators.id,
            { state.iterators with id = state.iterators.id - 1 } )
        else (ce.value.id, state.iterators)
      in
      let ent = { ce.value with id } in
      ce.value <- ent;
      let state' = { state with iterators } in
      match ce.target with
      | Area_characters { who; character_id } ->
          let p = get_player state' who in
          let found = ref false in
          let chars' =
            List.map
              (fun (ch : character_state) ->
                if ch.id = character_id then (
                  found := true;
                  { ch with entities = ch.entities @ [ ent ] })
                else ch)
              p.characters
          in
          if not !found then
            raise
              (Error.Core_internal_error
                 (Printf.sprintf "Character %d not found" character_id));
          with_player state' who { p with characters = chars' }
      | Area_combat_statuses who ->
          let p = get_player state' who in
          with_player state' who
            {
              p with
              combat_statuses = insert_at ce.target_index ent p.combat_statuses;
            }
      | Area_supports who ->
          let p = get_player state' who in
          with_player state' who
            { p with supports = insert_at ce.target_index ent p.supports }
      | Area_summons who ->
          let p = get_player state' who in
          with_player state' who
            { p with summons = insert_at ce.target_index ent p.summons }
      | Area_hands { who; _ } ->
          let p = get_player state' who in
          with_player state' who
            { p with hands = insert_at ce.target_index ent p.hands }
      | Area_pile { who; _ } ->
          let p = get_player state' who in
          with_player state' who
            { p with pile = insert_at ce.target_index ent p.pile }
      | Area_removed_entities who ->
          let p = get_player state' who in
          with_player state' who
            {
              p with
              removed_entities =
                insert_at ce.target_index (St_entity ent) p.removed_entities;
            })
  | Create_attachment ca ->
      let card_id =
        match ca.target with
        | (Area_hands { card_id; _ } | Area_pile { card_id; _ })
          when card_id <> 0 ->
            card_id
        | Area_hands _ | Area_pile _ ->
            raise
              (Error.Core_internal_error
                 "Attachments must be created with specified cardId")
        | _ ->
            raise
              (Error.Core_internal_error
                 "Attachments can only be created in hands or pile")
      in
      let id, iterators =
        if ca.value.id = 0 then
          ( state.iterators.id,
            { state.iterators with id = state.iterators.id - 1 } )
        else (ca.value.id, state.iterators)
      in
      let att = { ca.value with id } in
      ca.value <- att;
      let _ = Core_utils.get_entity_by_id state card_id in
      let state' = { state with iterators } in
      map_entity_in_state state' card_id
        (fun ch -> ch)
        (fun e -> { e with attachments = e.attachments @ [ att ] })
        (fun a -> a)
  | Move_entity mv -> (
      let state_removed, removed = Core_utils.remove_entity state mv.value.id in
      let latest =
        match removed with
        | St_entity e -> e
        | _ ->
            raise
              (Error.Core_internal_error "Move_entity only supports entities")
      in
      let entry_status =
        match mv.target with
        | Area_pile _ | Area_hands _ -> (
            match mv.reason with
            | Move_draw | Move_switch -> Pending_from_drawn
            | _ -> Pending)
        | _ -> Settled
      in
      let moved = { latest with entry_status } in
      match mv.target with
      | Area_characters { who; character_id } ->
          let p = get_player state_removed who in
          let found = ref false in
          let chars' =
            List.map
              (fun (ch : character_state) ->
                if ch.id = character_id then (
                  found := true;
                  {
                    ch with
                    entities = insert_at mv.target_index moved ch.entities;
                  })
                else ch)
              p.characters
          in
          if not !found then
            raise
              (Error.Core_internal_error
                 (Printf.sprintf "Character %d not found" character_id));
          with_player state_removed who { p with characters = chars' }
      | Area_combat_statuses who ->
          let p = get_player state_removed who in
          with_player state_removed who
            {
              p with
              combat_statuses =
                insert_at mv.target_index moved p.combat_statuses;
            }
      | Area_supports who ->
          let p = get_player state_removed who in
          with_player state_removed who
            { p with supports = insert_at mv.target_index moved p.supports }
      | Area_summons who ->
          let p = get_player state_removed who in
          with_player state_removed who
            { p with summons = insert_at mv.target_index moved p.summons }
      | Area_hands { who; _ } ->
          let p = get_player state_removed who in
          with_player state_removed who
            { p with hands = insert_at mv.target_index moved p.hands }
      | Area_pile { who; _ } ->
          let p = get_player state_removed who in
          with_player state_removed who
            { p with pile = insert_at mv.target_index moved p.pile }
      | Area_removed_entities who ->
          let p = get_player state_removed who in
          with_player state_removed who
            {
              p with
              removed_entities =
                insert_at mv.target_index (St_entity moved) p.removed_entities;
            })
  | Mark_entry_settled ent ->
      map_entity_in_state state ent.id
        (fun ch -> ch)
        (fun e -> { e with entry_status = Settled })
        (fun a -> a)
  | Remove_entity rm ->
      let state', removed =
        Core_utils.remove_entity state (any_id rm.old_state)
      in
      let who = area_who rm.from in
      let p = get_player state' who in
      with_player state' who
        { p with removed_entities = p.removed_entities @ [ removed ] }
  | Modify_entity_var mv ->
      if
        mv.value > Tags.default_variable_upper_bound
        || mv.value < Tags.default_variable_lower_bound
      then state
      else
        let target_id = any_id mv.state in
        let old_val_ref = ref 0 in
        let update_vars (vars : variables) =
          old_val_ref :=
            Option.value ~default:0 (StrMap.find_opt mv.var_name vars);
          StrMap.add mv.var_name mv.value vars
        in
        let state' =
          map_entity_in_state state target_id
            (fun ch -> { ch with variables = update_vars ch.variables })
            (fun e -> { e with variables = update_vars e.variables })
            (fun a -> { a with variables = update_vars a.variables })
        in
        mv.out_old_value <- !old_val_ref;
        mv.state <- Core_utils.get_entity_by_id state' target_id;
        state'
  | Transform_definition td ->
      let target_id = any_id td.state in
      let state' =
        match (td.state, td.new_def) with
        | St_character old_ch, `Character new_def ->
            let area = Core_utils.get_entity_area state target_id in
            let who = area_who area in
            let s1 =
              map_entity_in_state state target_id
                (fun ch -> { ch with definition = new_def })
                (fun e -> e)
                (fun a -> a)
            in
            let p = get_player s1 who in
            let prev_log =
              Option.value ~default:[]
                (IntMap.find_opt old_ch.definition.id p.round_skill_log)
            in
            let log' =
              p.round_skill_log
              |> IntMap.remove old_ch.definition.id
              |> IntMap.add new_def.id prev_log
            in
            with_player s1 who { p with round_skill_log = log' }
        | St_entity _, `Entity new_def ->
            map_entity_in_state state target_id
              (fun ch -> ch)
              (fun e -> { e with definition = new_def })
              (fun a -> a)
        | _ ->
            raise
              (Error.Core_internal_error
                 "Cannot transform definition from different types")
      in
      td.state <- Core_utils.get_entity_by_id state' target_id;
      state'
  | Reset_variables rv ->
      let target_id = any_id rv.state in
      let reset_map (var_configs : Tags.variable_config StrMap.t)
          (vars : variables) =
        StrMap.fold
          (fun k (cfg : Tags.variable_config) acc ->
            if
              rv.scope = `Usage_per_round
              && not (List.mem k Tags.usage_per_round_variable_names)
            then acc
            else StrMap.add k cfg.initial_value acc)
          var_configs vars
      in
      let state' =
        map_entity_in_state state target_id
          (fun ch ->
            {
              ch with
              variables = reset_map ch.definition.var_configs ch.variables;
            })
          (fun e ->
            {
              e with
              variables = reset_map e.definition.var_configs e.variables;
            })
          (fun a ->
            {
              a with
              variables = reset_map a.definition.var_configs a.variables;
            })
      in
      rv.state <- Core_utils.get_entity_by_id state' target_id;
      state'
  | Reset_dice rd ->
      let p = get_player state rd.who in
      with_player state rd.who { p with dice = Core_utils.sort_dice p rd.value }
  | Set_plunging_status { who; value } ->
      let p = get_player state who in
      with_player state who { p with plunging_status = value }
  | Set_player_flag { who; flag_name; value } ->
      let p = get_player state who in
      with_player state who (set_player_flag p flag_name value)
  | Mutate_extension_state { extension_id; new_state } ->
      let found = ref false in
      let extensions =
        List.map
          (fun (ext : extension_state) ->
            if ext.definition.id = extension_id then (
              found := true;
              { ext with state = new_state })
            else ext)
          state.extensions
      in
      if not !found then
        raise
          (Error.Core_internal_error
             (Printf.sprintf "Extension %d not found in state" extension_id));
      { state with extensions }
  | Push_round_skill_log { caller; skill_id } ->
      let key = caller.definition.id in
      let who = area_who (Core_utils.get_entity_area state caller.id) in
      let p = get_player state who in
      let cur =
        Option.value ~default:[] (IntMap.find_opt key p.round_skill_log)
      in
      let log' = IntMap.add key (cur @ [ skill_id ]) p.round_skill_log in
      with_player state who { p with round_skill_log = log' }
  | Remove_round_skill_log caller ->
      let key = caller.definition.id in
      let who = area_who (Core_utils.get_entity_area state caller.id) in
      let p = get_player state who in
      let log' = IntMap.remove key p.round_skill_log in
      with_player state who { p with round_skill_log = log' }
  | Clear_round_logs ->
      let p0, p1 = state.players in
      {
        state with
        players =
          ( { p0 with round_skill_log = IntMap.empty },
            { p1 with round_skill_log = IntMap.empty } );
      }
  | Clear_removed_entities ->
      let p0, p1 = state.players in
      {
        state with
        players =
          ({ p0 with removed_entities = [] }, { p1 with removed_entities = [] });
      }
  | Push_phase_damage_log de ->
      let p = get_player state de.dmg_target_who in
      with_player state de.dmg_target_who
        { p with phase_damage_log = p.phase_damage_log @ [ de ] }
  | Push_phase_reaction_log re ->
      let p = get_player state re.rx_via_who in
      with_player state re.rx_via_who
        { p with phase_reaction_log = p.phase_reaction_log @ [ re ] }
  | Clear_phase_logs ->
      let p0, p1 = state.players in
      {
        state with
        players =
          ( { p0 with phase_damage_log = []; phase_reaction_log = [] },
            { p1 with phase_damage_log = []; phase_reaction_log = [] } );
      }

let stringify_mutation (m : mutation) : string option =
  match m with
  | Change_phase { new_phase; _ } ->
      Some ("Change phase to " ^ phase_type_to_string new_phase)
  | Step_round -> Some "Step round number"
  | Switch_turn -> Some "Switch turn"
  | Set_winner w ->
      Some (Printf.sprintf "Set winner to %d" (Player_id.to_int w))
  | Switch_active { who; value } ->
      Some
        (Printf.sprintf "Switch active of player %d to %s"
           (Player_id.to_int who)
           (stringify_state (St_character value)))
  | Swap_character_position { who; c0; c1 } ->
      Some
        (Printf.sprintf "Swap character position of player %d: %s and %s"
           (Player_id.to_int who)
           (stringify_state (St_character c0))
           (stringify_state (St_character c1)))
  | Create_character { who; value } ->
      Some
        (Printf.sprintf "Create character %s for player %d"
           (stringify_state (St_character value))
           (Player_id.to_int who))
  | Create_entity { target; value; _ } ->
      Some
        (Printf.sprintf "Create entity %s in %s"
           (stringify_state (St_entity value))
           (stringify_entity_area target))
  | Create_attachment { target; value } ->
      Some
        (Printf.sprintf "Create attachment %s in %s"
           (stringify_state (St_attachment value))
           (stringify_entity_area target))
  | Move_entity { value; target; target_index; reason; _ } ->
      let idx_str =
        match target_index with Some n -> string_of_int n | None -> "end"
      in
      Some
        (Printf.sprintf "Move entity %s to %s (index: %s) because %s"
           (stringify_state (St_entity value))
           (stringify_entity_area target)
           idx_str
           (move_entity_reason_to_string reason))
  | Remove_entity { old_state; reason; _ } ->
      Some
        (Printf.sprintf "Removed entity %s because %s"
           (stringify_state old_state)
           (remove_entity_reason_to_string reason))
  | Modify_entity_var { state; var_name; value; _ } ->
      Some
        (Printf.sprintf "Modify variable %s of %s to %d" var_name
           (stringify_state state) value)
  | Transform_definition { state; new_def } ->
      let ty, id =
        match new_def with
        | `Character d -> ("character", d.id)
        | `Entity d -> (Tags.entity_type_to_string d.entity_type, d.id)
      in
      Some
        (Printf.sprintf "Transform definition of %s to [%s:%d]"
           (stringify_state state) ty id)
  | Reset_variables { state; scope } ->
      let sc =
        match scope with `All -> "all" | `Usage_per_round -> "usagePerRound"
      in
      Some
        (Printf.sprintf "Reset variables of %s (%s)" (stringify_state state) sc)
  | Reset_dice { who; value; _ } ->
      let ds =
        value
        |> List.map (fun d -> string_of_int (Dice_type.to_int d))
        |> String.concat ","
      in
      Some
        (Printf.sprintf "Reset dice of player %d to [%s]" (Player_id.to_int who)
           ds)
  | Set_plunging_status { who; value } ->
      Some
        (Printf.sprintf "Set player %d plunging status to %s"
           (Player_id.to_int who)
           (show_plunging_status value))
  | Set_player_flag { who; flag_name; value } ->
      Some
        (Printf.sprintf "Set player %d flag %s to %b" (Player_id.to_int who)
           (player_flag_to_string flag_name)
           value)
  | Push_round_skill_log { caller; skill_id } ->
      Some
        (Printf.sprintf "Push round skill log %d into %s" skill_id
           (stringify_state (St_character caller)))
  | Remove_round_skill_log caller ->
      Some
        (Printf.sprintf "Remove round skill log of [character:%d] from %s"
           caller.definition.id
           (stringify_state (St_character caller)))
  | Mutate_extension_state { extension_id; new_state } ->
      Some
        (Printf.sprintf "Mutate state of extension %d to %s" extension_id
           (Yojson.Safe.to_string new_state))
  | Step_random _ | Step_id _ | Mark_entry_settled _ | Clear_round_logs
  | Clear_removed_entities | Push_phase_damage_log _ | Push_phase_reaction_log _
  | Clear_phase_logs ->
      None
