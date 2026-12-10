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
module Proto = Nerd_typings.Proto
open Core_types

let expose_one mutator em =
  State_mutator.notify mutator ~exposed_mutations:[ em ]

let notify_both mutator make_em =
  List.iter
    (fun who ->
      let state = Io.expose_state who mutator.State_mutator.state in
      let notif =
        Proto.Notification.Notification.make ~state ~mutation:[ make_em who ] ()
      in
      Game_effects.perform_notify ~who ~notification:notif)
    [ Player_id.P0; Player_id.P1 ]

let set_player_status mutator who status =
  let em =
    Proto.Mutation.ExposedMutation.make
      ~mutation:
        (`Player_status_change
           (Proto.Mutation.PlayerStatusChangeEM.make ~who:(Player_id.to_int who)
              ~status ()))
      ()
  in
  let state = Io.expose_state who mutator.State_mutator.state in
  let notif = Proto.Notification.Notification.make ~state ~mutation:[ em ] () in
  Game_effects.perform_notify ~who ~notification:notif

let perform_player_rpc mutator who request =
  if mutator.State_mutator.state.phase = Game_end then
    raise (Error.Core_internal_error "Game ended before RPC");
  set_player_status mutator who
    (match request with
    | `Action _ -> PLAYER_STATUS_ACTING
    | `Choose_active _ -> PLAYER_STATUS_CHOOSING_ACTIVE
    | `Select_card _ -> PLAYER_STATUS_SELECTING_CARDS
    | `Select_option _ -> PLAYER_STATUS_SELECTING_OPTIONS
    | `Reroll_dice _ -> PLAYER_STATUS_REROLLING
    | `Switch_hands _ -> PLAYER_STATUS_SWITCHING_HANDS
    | `not_set -> PLAYER_STATUS_UNSPECIFIED);
  Fun.protect
    ~finally:(fun () -> set_player_status mutator who PLAYER_STATUS_UNSPECIFIED)
    (fun () ->
      let pb_req = Proto.Rpc.Request.make ~request () in
      Game_effects.perform_rpc ~who ~request:pb_req)

let make_ops_handle (batch : Event_batch.t) : ops_handle =
  let m = batch.mutator in
  let state () = m.state in
  let rec apply_aura (target : character_state) (dmg_type : Damage_type.t)
      (opt : apply_aura_options) =
    if get_var_or_zero "alive" (St_character target) = 0 then ()
    else
      let target_aura =
        Aura.of_int (get_var_or_zero "aura" (St_character target))
        |> Option.value ~default:Aura.None
      in
      let new_aura, reaction =
        Core_reaction.get_reaction ~damage_type:dmg_type ~target_aura
          ~enabled_lunar_reactions:opt.enabled_lunar_reactions
      in
      let do_apply_aura () =
        let target_latest = Core_utils.get_entity_by_id (state ()) target.id in
        ignore
          (State_mutator.mutate m
             (Modify_entity_var
                {
                  state = target_latest;
                  var_name = "aura";
                  value = Aura.to_int new_aura;
                  direction = Dir_none;
                  out_old_value = 0;
                }));
        if Option.is_none opt.from_damage then
          expose_one m
            (Proto.Mutation.ExposedMutation.make
               ~mutation:
                 (`Apply_aura
                    (Proto.Mutation.ApplyAuraEM.make
                       ~element_type:(Damage_type.to_proto dmg_type)
                       ~target_id:target.id
                       ~target_definition_id:target.definition.id
                       ~reaction_type:
                         (match reaction with
                         | None -> REACTION_TYPE_UNSPECIFIED
                         | Some r -> Reaction.to_proto r)
                       ~old_aura:(Aura.to_proto target_aura)
                       ~new_aura:(Aura.to_proto new_aura) ()))
               ())
      in
      let record_reaction r =
        let rx_info =
          {
            reaction_type = r;
            via = opt.via;
            target;
            from_damage = opt.from_damage;
          }
        in
        let rx_via_who =
          area_who (State_mutator.get_entity_area m (any_id opt.via.caller))
        in
        let rx_target_who =
          area_who (State_mutator.get_entity_area m target.id)
        in
        let re =
          { rx_on_time_state = state (); rx_info; rx_via_who; rx_target_who }
        in
        ignore (State_mutator.mutate m (Push_phase_reaction_log re));
        Event_batch.enqueue batch
          (Queued_event (Ev_on_reaction, Arg_reaction re));
        (rx_info, rx_via_who, rx_target_who)
      in
      match reaction with
      | None -> do_apply_aura ()
      | Some r ->
          let rx_info, rx_via_who, rx_target_who =
            if Option.is_none opt.from_damage then record_reaction r
            else
              let rx_via_who =
                area_who
                  (State_mutator.get_entity_area m (any_id opt.via.caller))
              in
              let rx_target_who =
                area_who (State_mutator.get_entity_area m target.id)
              in
              ( {
                  reaction_type = r;
                  via = opt.via;
                  target;
                  from_damage = opt.from_damage;
                },
                rx_via_who,
                rx_target_who )
          in
          let where, here =
            if Player_id.equal rx_via_who rx_target_who then
              (Query_ast.My, Query_ast.Opp)
            else (Query_ast.Opp, Query_ast.My)
          in
          let mrx =
            {
              mrx_on_time_state = state ();
              mrx_info = rx_info;
              mrx_where = where;
              mrx_here = here;
              mrx_cancel_apply_aura = false;
              mrx_cancel_core_effects = false;
            }
          in
          let arg = Arg_modify_reaction mrx in
          Event_batch.dispatch_inline batch (Ev_modify_reaction, arg);
          if not mrx.mrx_cancel_apply_aura then do_apply_aura ();
          if not mrx.mrx_cancel_core_effects then
            Option.iter
              (fun sk ->
                Event_batch.run_inline_skill batch opt.via.caller sk arg)
              (Reaction_skills.get_reaction_skill r)
  and damage (info : damage_info) =
    let final_info, dmg_log =
      if info.dmg_type = Damage_type.Piercing then (info, "")
      else
        let md =
          {
            md_on_time_state = state ();
            md_base = info;
            md_new_damage_type = None;
            md_increased = 0;
            md_multiplied = None;
            md_divider = 1;
            md_decreased = 0;
            md_log = "";
          }
        in
        let md_arg = Arg_modify_damage md in
        Event_batch.dispatch_inline batch (Ev_modify_damage_0, md_arg);
        (* Reaction bonus & onReaction before modifyDamage1..3 *)
        let cur_info = eval_damage_info md in
        let _, rx =
          Core_reaction.get_reaction ~damage_type:cur_info.dmg_type
            ~target_aura:cur_info.target_aura
            ~enabled_lunar_reactions:cur_info.enabled_lunar_reactions
        in
        md.md_increased <-
          md.md_increased + Core_reaction.reaction_damage_bonus rx;
        (match rx with
        | None -> ()
        | Some r ->
            let post_rx_info = eval_damage_info md in
            let rx_info =
              {
                reaction_type = r;
                via = info.via;
                target = info.target;
                from_damage = Some post_rx_info;
              }
            in
            let rx_via_who =
              area_who
                (State_mutator.get_entity_area m (any_id info.via.caller))
            in
            let rx_target_who =
              area_who (State_mutator.get_entity_area m info.target.id)
            in
            let re =
              {
                rx_on_time_state = state ();
                rx_info;
                rx_via_who;
                rx_target_who;
              }
            in
            ignore (State_mutator.mutate m (Push_phase_reaction_log re));
            Event_batch.enqueue batch
              (Queued_event (Ev_on_reaction, Arg_reaction re)));
        Event_batch.dispatch_inline batch (Ev_modify_damage_1, md_arg);
        Event_batch.dispatch_inline batch (Ev_modify_damage_2, md_arg);
        Event_batch.dispatch_inline batch (Ev_modify_damage_3, md_arg);
        (eval_damage_info md, md.md_log)
    in
    let rec_dmg = Event_batch.record_damage batch final_info dmg_log in
    let old_health = get_var_or_zero "health" (St_character info.target) in
    let target_latest = Core_utils.get_entity_by_id (state ()) info.target.id in
    ignore
      (State_mutator.mutate m
         (Modify_entity_var
            {
              state = target_latest;
              var_name = "health";
              value = rec_dmg.new_health;
              direction = Dir_decrease;
              out_old_value = 0;
            }));
    expose_one m
      (Proto.Mutation.ExposedMutation.make
         ~mutation:
           (`Damage
              (Proto.Mutation.DamageEM.make
                 ~damage_type:(Damage_type.to_proto final_info.dmg_type)
                 ~value:final_info.value ~target_id:info.target.id
                 ~target_definition_id:info.target.definition.id
                 ~source_id:(any_id info.source)
                 ~source_definition_id:(any_def_id info.source)
                 ~is_skill_main_damage:rec_dmg.is_skill_main_damage
                 ~reaction_type:
                   (match rec_dmg.reaction with
                   | None -> REACTION_TYPE_UNSPECIFIED
                   | Some r -> Reaction.to_proto r)
                 ~cause_defeated:(old_health > 0 && rec_dmg.new_health = 0)
                 ~old_aura:(Aura.to_proto info.target_aura)
                 ~new_aura:(Aura.to_proto rec_dmg.new_aura)
                 ~old_health ~new_health:rec_dmg.new_health
                 ~heal_kind:HEAL_KIND_NOT_A_HEAL ()))
         ());
    if
      final_info.dmg_type <> Damage_type.Physical
      && final_info.dmg_type <> Damage_type.Piercing
    then
      apply_aura info.target final_info.dmg_type
        {
          from_damage = Some final_info;
          via = final_info.via;
          enabled_lunar_reactions = final_info.enabled_lunar_reactions;
        }
  and heal (value : int) (target : character_state) ~(via : skill_info)
      ~(kind : heal_kind) =
    let alive = get_var_or_zero "alive" (St_character target) in
    let target' =
      if alive = 0 then
        if kind = Heal_revive then (
          ignore
            (State_mutator.mutate m
               (Modify_entity_var
                  {
                    state = St_character target;
                    var_name = "alive";
                    value = 1;
                    direction = Dir_increase;
                    out_old_value = 0;
                  }));
          let revived =
            match Core_utils.get_entity_by_id (state ()) target.id with
            | St_character c -> c
            | _ -> assert false
          in
          Event_batch.enqueue batch
            (Queued_event
               ( Ev_on_revive,
                 Arg_revive { on_time_state = state (); target = revived } ));
          Some revived)
        else None
      else
        let hp = get_var_or_zero "health" (St_character target) in
        if hp = 0 <> (kind = Heal_immune_defeated) then
          raise
            (Error.Core_internal_error
               "Character with 0 health can only be healed with immuneDefeated")
        else Some target
    in
    match target' with
    | None -> ()
    | Some tgt ->
        let hp = get_var_or_zero "health" (St_character tgt) in
        let max_hp = get_var_or_zero "maxHealth" (St_character tgt) in
        let final_val = min value (max_hp - hp) in
        let heal_id = State_mutator.step_id m in
        let base_heal =
          {
            heal_id;
            cancelled = false;
            expected_value = value;
            value = final_val;
            heal_kind = kind;
            source = via.caller;
            via;
            target = tgt;
            log = "";
          }
        in
        let mh =
          {
            mh_on_time_state = state ();
            mh_base = base_heal;
            mh_cancelled = false;
            mh_increased = 0;
            mh_decreased = 0;
            mh_log = "";
          }
        in
        let mh_arg = Arg_modify_heal mh in
        Event_batch.dispatch_inline batch (Ev_modify_heal_0, mh_arg);
        Event_batch.dispatch_inline batch (Ev_modify_heal_1, mh_arg);
        let heal_info = eval_heal_info mh in
        if not heal_info.cancelled then (
          let new_health =
            if kind = Heal_immune_defeated then heal_info.value
            else hp + heal_info.value
          in
          let latest_tgt = Core_utils.get_entity_by_id (state ()) tgt.id in
          ignore
            (State_mutator.mutate m
               (Modify_entity_var
                  {
                    state = latest_tgt;
                    var_name = "health";
                    value = new_health;
                    direction = Dir_increase;
                    out_old_value = 0;
                  }));
          let aura_pb =
            Aura.of_int (get_var_or_zero "aura" (St_character tgt))
            |> Option.value ~default:Aura.None
            |> Aura.to_proto
          in
          expose_one m
            (Proto.Mutation.ExposedMutation.make
               ~mutation:
                 (`Damage
                    (Proto.Mutation.DamageEM.make ~damage_type:DAMAGE_TYPE_HEAL
                       ~value:heal_info.value ~target_id:tgt.id
                       ~target_definition_id:tgt.definition.id
                       ~source_id:(any_id via.caller)
                       ~source_definition_id:(any_def_id via.caller)
                       ~is_skill_main_damage:false
                       ~reaction_type:REACTION_TYPE_UNSPECIFIED
                       ~cause_defeated:false ~old_aura:aura_pb ~new_aura:aura_pb
                       ~old_health:hp ~new_health
                       ~heal_kind:(Io.expose_heal_kind (Some kind))
                       ()))
               ());
          Event_batch.enqueue batch
            (Queued_event
               ( Ev_on_damage_or_heal,
                 Arg_heal { on_time_state = state (); info = heal_info } )))
  and set_variable (target : any_state) (info : variable_change_info)
      (via : skill_info) =
    let latest_target =
      Core_utils.get_entity_by_id (state ()) (any_id target)
    in
    let should_run =
      if List.mem info.var_name Tags.variables_with_change_events then (
        let arg =
          Arg_change_variable
            { on_time_state = state (); entity = latest_target; info }
        in
        Event_batch.dispatch_inline batch (Ev_modify_change_variable, arg);
        not info.cancelled)
      else true
    in
    ignore via;
    if should_run then (
      ignore
        (State_mutator.mutate m
           (Modify_entity_var
              {
                state = latest_target;
                var_name = info.var_name;
                value = info.new_value;
                direction = info.direction;
                out_old_value = 0;
              }));
      let updated_target =
        Core_utils.get_entity_by_id (state ()) (any_id target)
      in
      Event_batch.enqueue batch
        (Queued_event
           ( Ev_on_change_variable,
             Arg_change_variable
               { on_time_state = state (); entity = updated_target; info } )))
  and dispose (target : any_state) ?(reason = Remove_unspecified)
      ?(direct = false) ~(via : skill_info) () =
    let latest_target =
      Core_utils.get_entity_by_id (state ()) (any_id target)
    in
    (match latest_target with
    | St_character _ -> raise (Error.Data_error "Cannot dispose a character")
    | _ -> ());
    let target_after_usage =
      match latest_target with
      | St_entity ent
        when (not direct)
             && get_var_or_zero "usage" latest_target > 0
             && ent.definition.dispose_when_usage_is_zero ->
          let cur = get_var_or_zero "usage" latest_target in
          set_variable latest_target
            {
              var_name = "usage";
              old_value = cur;
              new_value = 0;
              diff_value = -cur;
              direction = Dir_decrease;
              cancelled = false;
            }
            via;
          Core_utils.get_entity_by_id (state ()) (any_id target)
      | _ -> latest_target
    in
    let from = State_mutator.get_entity_area m (any_id target_after_usage) in
    Event_batch.enqueue batch
      (Queued_event
         ( Ev_on_dispose,
           Arg_dispose
             {
               on_time_state = state ();
               entity = target_after_usage;
               reason;
               from;
               via = Some via;
             } ));
    ignore
      (State_mutator.mutate m
         (Remove_entity { from; old_state = target_after_usage; reason }));
    match target_after_usage with
    | St_entity ent -> ignore (State_mutator.mutate m (Mark_entry_settled ent))
    | _ -> ()
  and insert_entity_on_stage (ent_or_def : entity_or_def) (area : entity_area)
      (via : skill_info) (opt : insert_entity_options) :
      entity_state option * entity_state option =
    (match area with
    | Area_hands _ | Area_pile _ ->
        raise
          (Error.Data_error "insert_entity_on_stage is for on-stage areas only")
    | _ -> ());
    let def =
      match ent_or_def with
      | Existing_entity e -> e.definition
      | Fresh_entity_def d -> d
    in
    let entities_at_area () =
      Core_utils.all_entities_at_area (state ()) area
      |> List.filter_map (function St_entity e -> Some e | _ -> None)
    in
    let at_area = entities_at_area () in
    let has_immune_control =
      List.exists
        (fun (e : entity_state) ->
          e.definition.entity_type = Status
          && List.mem Tags.Immune_control e.definition.tags)
        at_area
    in
    if
      has_immune_control && def.entity_type = Status
      && List.mem Tags.Disable_skill def.tags
    then (None, None)
    else
      let old_state = Core_utils.should_enter_override at_area def in
      let at_area' =
        match def.conflict_with with
        | None -> at_area
        | Some cw ->
            let candidates =
              match (cw.cross_character, area) with
              | true, Area_characters { who; _ } ->
                  (get_player (state ()) who).characters
                  |> List.concat_map (fun (ch : character_state) -> ch.entities)
              | _ -> at_area
            in
            let moving_id =
              match ent_or_def with
              | Existing_entity e -> Some e.id
              | Fresh_entity_def _ -> None
            in
            List.iter
              (fun (e : entity_state) ->
                let is_old =
                  match old_state with Some o -> o.id = e.id | None -> false
                in
                let is_self =
                  match moving_id with Some mid -> mid = e.id | None -> false
                in
                if
                  (not is_old) && (not is_self)
                  && List.mem e.definition.id cw.ids
                then dispose (St_entity e) ~via ())
              candidates;
            entities_at_area ()
      in
      let incoming_vars =
        match ent_or_def with
        | Existing_entity e -> e.variables
        | Fresh_entity_def _ ->
            Option.value ~default:StrMap.empty
              opt.create_opts.override_variables
      in
      let new_vars =
        Core_utils.get_inserted_state_variables ~state:(state ())
          ~old_vars:
            (Option.map (fun (o : entity_state) -> o.variables) old_state)
          ~var_configs:def.var_configs ~incoming_vars
          ~modify_overridden_only:
            opt.create_opts.modify_overridden_variables_only
      in
      let move_from =
        match ent_or_def with
        | Existing_entity e -> Some (State_mutator.get_entity_area m e.id)
        | Fresh_entity_def _ -> None
      in
      let new_state_id_opt =
        match old_state with
        | Some old ->
            (match (move_from, ent_or_def) with
            | Some mf, Existing_entity ent ->
                if opt.move_reason <> Some Move_equip then
                  raise
                    (Error.Core_internal_error
                       "Override existing state by moving entity is only \
                        allowed for reason=equip");
                ignore
                  (State_mutator.mutate m
                     (Remove_entity
                        {
                          from = mf;
                          old_state = St_entity ent;
                          reason = Remove_equip_overridden;
                        }))
            | _ -> ());
            StrMap.iter
              (fun k v ->
                let latest_old =
                  Core_utils.get_entity_by_id (state ()) old.id
                in
                ignore
                  (State_mutator.mutate m
                     (Modify_entity_var
                        {
                          state = latest_old;
                          var_name = k;
                          value = v;
                          direction = Dir_increase;
                          out_old_value = 0;
                        })))
              new_vars;
            Some old.id
        | None -> (
            let cap_full =
              match area with
              | Area_summons _ ->
                  List.length at_area' >= (state ()).config.max_summons_count
              | Area_supports _ ->
                  List.length at_area' >= (state ()).config.max_supports_count
              | _ -> false
            in
            if cap_full then None
            else
              match (move_from, ent_or_def) with
              | Some mf, Existing_entity ent ->
                  List.iter
                    (fun (att : attachment_state) ->
                      ignore
                        (State_mutator.mutate m
                           (Remove_entity
                              {
                                from = mf;
                                old_state = St_attachment att;
                                reason = Remove_parent_moved;
                              })))
                    ent.attachments;
                  let latest_ent =
                    match Core_utils.get_entity_by_id (state ()) ent.id with
                    | St_entity e -> e
                    | _ -> assert false
                  in
                  ignore
                    (State_mutator.mutate m
                       (Move_entity
                          {
                            value = latest_ent;
                            from = mf;
                            target = area;
                            target_index = None;
                            reason =
                              Option.value ~default:Move_unspecified
                                opt.move_reason;
                          }));
                  Some ent.id
              | _ -> (
                  let ent : entity_state =
                    {
                      id = 0;
                      definition = def;
                      entry_status = Settled;
                      variables = new_vars;
                      attachments = [];
                    }
                  in
                  match
                    State_mutator.mutate m
                      (Create_entity
                         { target = area; target_index = None; value = ent })
                  with
                  | Create_entity ce -> Some ce.value.id
                  | _ -> assert false))
      in
      match new_state_id_opt with
      | None -> (None, None)
      | Some nid ->
          let new_st =
            match Core_utils.get_entity_by_id (state ()) nid with
            | St_entity e -> e
            | _ -> assert false
          in
          if Option.is_none move_from then
            Event_batch.enqueue batch
              (Queued_event
                 ( Ev_on_enter,
                   Arg_enter
                     {
                       on_time_state = state ();
                       info =
                         {
                           new_state = St_entity new_st;
                           overridden =
                             Option.map (fun e -> St_entity e) old_state;
                         };
                     } ));
          (old_state, Some new_st)
  and create_attachment (host : entity_state) (def : attachment_definition)
      (opt : create_entity_options) : attachment_state option =
    let host_latest =
      match Core_utils.get_entity_by_id (state ()) host.id with
      | St_entity e -> e
      | _ -> raise (Error.Data_error "Attachment host must be an entity")
    in
    let area = State_mutator.get_entity_area m host_latest.id in
    (match area with
    | Area_hands _ | Area_pile _ -> ()
    | _ ->
        raise
          (Error.Data_error
             "Attachments can only be created on cards in hands or pile"));
    let old_att =
      List.find_opt
        (fun (a : attachment_state) -> a.definition.id = def.id)
        host_latest.attachments
    in
    let incoming_vars =
      Option.value ~default:StrMap.empty opt.override_variables
    in
    let new_vars =
      Core_utils.get_inserted_state_variables ~state:(state ())
        ~old_vars:
          (Option.map (fun (o : attachment_state) -> o.variables) old_att)
        ~var_configs:def.var_configs ~incoming_vars
        ~modify_overridden_only:opt.modify_overridden_variables_only
    in
    let att_id =
      match old_att with
      | Some old ->
          StrMap.iter
            (fun k v ->
              let latest_old = Core_utils.get_entity_by_id (state ()) old.id in
              ignore
                (State_mutator.mutate m
                   (Modify_entity_var
                      {
                        state = latest_old;
                        var_name = k;
                        value = v;
                        direction = Dir_increase;
                        out_old_value = 0;
                      })))
            new_vars;
          old.id
      | None -> (
          let att : attachment_state =
            { id = 0; definition = def; variables = new_vars }
          in
          match
            State_mutator.mutate m
              (Create_attachment { target = area; value = att })
          with
          | Create_attachment ca -> ca.value.id
          | _ -> assert false)
    in
    let new_att =
      match Core_utils.get_entity_by_id (state ()) att_id with
      | St_attachment a -> a
      | _ -> assert false
    in
    Event_batch.enqueue batch
      (Queued_event
         ( Ev_on_enter,
           Arg_enter
             {
               on_time_state = state ();
               info =
                 {
                   new_state = St_attachment new_att;
                   overridden = Option.map (fun a -> St_attachment a) old_att;
                 };
             } ));
    Some new_att
  and insert_hand_card ~(for_immediate_play : bool) (who : Player_id.t)
      (mut : mutation) : entity_state option =
    let applied = State_mutator.mutate m mut in
    let card_opt =
      match applied with
      | Create_entity ce -> Some ce.value
      | Move_entity mv -> (
          match Core_utils.get_entity_by_id (state ()) mv.value.id with
          | St_entity e -> Some e
          | _ -> None)
      | _ -> None
    in
    (if not for_immediate_play then
       let p = get_player (state ()) who in
       if List.length p.hands > (state ()).config.max_hands_count then
         match card_opt with
         | Some card ->
             ignore
               (State_mutator.mutate m
                  (Remove_entity
                     {
                       from = Area_hands { who; card_id = 0 };
                       old_state = St_entity card;
                       reason = Remove_overflow;
                     }))
         | None -> ());
    card_opt
  and draw_cards (who : Player_id.t) (count : int) : entity_state list =
    let rec loop i acc =
      if i >= count then List.rev acc
      else
        let p = get_player (state ()) who in
        match p.pile with
        | [] -> List.rev acc
        | card :: _ ->
            let mv =
              Move_entity
                {
                  value = card;
                  from = Area_pile { who; card_id = 0 };
                  target = Area_hands { who; card_id = 0 };
                  target_index = None;
                  reason = Move_draw;
                }
            in
            ignore (insert_hand_card ~for_immediate_play:false who mv);
            loop (i + 1) (card :: acc)
    in
    loop 0 []
  and create_hand_card (who : Player_id.t) (def : entity_definition)
      ?(for_immediate_play = false) (opt : create_entity_options) :
      entity_state option =
    (match def.entity_type with
    | Support | Equipment | Event_card -> ()
    | ty ->
        raise
          (Error.Data_error
             (Printf.sprintf "Cannot create entity of type '%s' in hand."
                (Tags.entity_type_to_string ty))));
    let incoming_vars =
      Option.value ~default:StrMap.empty opt.override_variables
    in
    let variables =
      Core_utils.get_inserted_state_variables ~state:(state ()) ~old_vars:None
        ~var_configs:def.var_configs ~incoming_vars
        ~modify_overridden_only:false
    in
    let card : entity_state =
      {
        id = 0;
        definition = def;
        entry_status = (if for_immediate_play then Settled else Pending);
        variables;
        attachments = [];
      }
    in
    insert_hand_card ~for_immediate_play who
      (Create_entity
         {
           target = Area_hands { who; card_id = 0 };
           target_index = None;
           value = card;
         })
  and insert_pile_cards (payloads : insert_pile_payload list)
      (strategy : insert_pile_strategy) (who : Player_id.t) =
    let target = Area_pile { who; card_id = 0 } in
    let initial_player = get_player (state ()) who in
    let initial_len = List.length initial_player.pile in
    let avail = max 0 ((state ()).config.max_pile_count - initial_len) in
    let payloads = CCList.take avail payloads in
    if payloads = [] then ()
    else
      let emit payload target_index =
        let mut =
          match payload with
          | Insert_new_card { def; opts } ->
              let incoming_vars =
                Option.value ~default:StrMap.empty opts.override_variables
              in
              let variables =
                Core_utils.get_inserted_state_variables ~state:(state ())
                  ~old_vars:None ~var_configs:def.var_configs ~incoming_vars
                  ~modify_overridden_only:false
              in
              Create_entity
                {
                  target;
                  target_index;
                  value =
                    {
                      id = 0;
                      definition = def;
                      entry_status = Pending;
                      variables;
                      attachments = [];
                    };
                }
          | Insert_move_card { card; from; reason } ->
              Move_entity { value = card; from; target; target_index; reason }
        in
        ignore (State_mutator.mutate m mut)
      in
      let count = List.length payloads in
      match strategy with
      | Pile_top -> List.iter (fun p -> emit p (Some 0)) payloads
      | Pile_bottom -> List.iter (fun p -> emit p (Some initial_len)) payloads
      | Pile_random ->
          List.iter
            (fun p ->
              let idx = State_mutator.step_random m mod (initial_len + 1) in
              emit p (Some idx))
            payloads
      | Pile_space_around ->
          let spaces = count + 1 in
          let step = initial_len / spaces in
          let rest = initial_len mod spaces in
          let j = ref step in
          List.iteri
            (fun i p ->
              if i < rest then incr j;
              emit p (Some (i + !j));
              j := !j + step)
            payloads
      | Pile_top_range n ->
          let range = max 1 (min n initial_len) in
          List.iter
            (fun p ->
              let idx = State_mutator.step_random m mod range in
              emit p (Some idx))
            payloads
      | Pile_top_index n ->
          let idx = min n initial_len in
          List.iter (fun p -> emit p (Some idx)) payloads
  and switch_active (who : Player_id.t) (target : character_state)
      ?(via : skill_info option) ?(from_reaction = false) ?(fast : bool option)
      () =
    let p = get_player (state ()) who in
    let from_char = Core_utils.get_active_character_opt p in
    match from_char with
    | Some fc when fc.id = target.id -> ()
    | _ ->
        let blocked =
          match (via, from_char) with
          | Some _, Some fc ->
              List.exists
                (fun (e : entity_state) ->
                  e.definition.entity_type = Status
                  && List.mem Tags.Immune_control e.definition.tags)
                fc.entities
          | _ -> false
        in
        if blocked then ()
        else (
          ignore
            (State_mutator.mutate m (Switch_active { who; value = target }));
          let via_skill_definition_id =
            if from_reaction then Some (Reaction.to_int Overloaded)
            else Option.map (fun (v : skill_info) -> v.definition.id) via
          in
          let from_action : Proto.Mutation.SwitchActiveFromAction.t =
            match fast with
            | None -> SWITCH_ACTIVE_FROM_ACTION_NONE
            | Some true -> SWITCH_ACTIVE_FROM_ACTION_FAST
            | Some false -> SWITCH_ACTIVE_FROM_ACTION_SLOW
          in
          expose_one m
            (Proto.Mutation.ExposedMutation.make
               ~mutation:
                 (`Switch_active
                    (Proto.Mutation.SwitchActiveEM.make
                       ~who:(Player_id.to_int who) ~character_id:target.id
                       ~character_definition_id:target.definition.id
                       ?via_skill_definition_id ~from_action ()))
               ());
          ignore
            (State_mutator.mutate m
               (Set_plunging_status { who; value = Plunging_eligible }));
          let switch_info =
            { who; from_char; via; to_char = target; from_reaction; fast }
          in
          Event_batch.enqueue batch
            (Queued_event
               ( Ev_on_switch_active,
                 Arg_switch_active
                   { on_time_state = state (); info = switch_info } )))
  and generate_dice (who : Player_id.t) (dice : Dice_type.t list) =
    let p = get_player (state ()) who in
    let avail = max 0 ((state ()).config.max_dice_count - List.length p.dice) in
    let added = CCList.take avail dice in
    if added <> [] then (
      ignore
        (State_mutator.mutate m
           (Reset_dice
              {
                who;
                value = p.dice @ added;
                reason = Dice_generate;
                conversion_target_hint = None;
              }));
      Event_batch.enqueue batch
        (Queued_event
           ( Ev_on_generate_dice,
             Arg_generate_dice { on_time_state = state (); who; dice = added }
           )))
  and convert_dice (who : Player_id.t) (target : Dice_type.t)
      (count : [ `Count of int | `All ]) =
    let p = get_player (state ()) who in
    let next_dice = Core_utils.compute_convert_dice p target count in
    ignore
      (State_mutator.mutate m
         (Reset_dice
            {
              who;
              value = next_dice;
              reason = Dice_convert;
              conversion_target_hint = Some target;
            }))
  and absorb_dice (who : Player_id.t) (strategy : [ `Seq | `Diff ])
      (count : int) : Dice_type.t list =
    let p = get_player (state ()) who in
    let counts = Core_utils.count_dice p.dice in
    let module M = CCMap.Make (Dice_type) in
    let sorted =
      Nerd_utils.to_sorted_by p.dice (fun d ->
          [
            (if Dice_type.equal d Dice_type.Omni then 1. else 0.);
            float_of_int (-M.find d counts);
            float_of_int (Nerd_utils.Dice.dice_index d);
          ])
    in
    let collected, rest =
      match strategy with
      | `Seq -> (CCList.take count sorted, CCList.drop count sorted)
      | `Diff ->
          let rec pick acc rem = function
            | [] -> (List.rev acc, List.rev rem)
            | d :: ds ->
                if
                  List.length acc < count
                  && (Dice_type.equal d Dice_type.Omni
                     || not (List.exists (Dice_type.equal d) acc))
                then pick (d :: acc) rem ds
                else pick acc (d :: rem) ds
          in
          pick [] [] sorted
    in
    ignore
      (State_mutator.mutate m
         (Reset_dice
            {
              who;
              value = rest;
              reason = Dice_absorb;
              conversion_target_hint = None;
            }));
    collected
  in
  {
    get_state = state;
    get_mode = (fun () -> batch.mode);
    get_entity_area = (fun id -> State_mutator.get_entity_area m id);
    mutate = (fun mut -> State_mutator.mutate m mut);
    log = (fun ty msg -> State_mutator.log m ty msg);
    damage;
    apply = apply_aura;
    heal;
    set_variable;
    dispose;
    insert_entity_on_stage;
    create_attachment;
    create_hand_card;
    draw_cards;
    insert_pile_cards;
    switch_active;
    generate_dice;
    convert_dice;
    absorb_dice;
    swap_character_position =
      (fun who c0 c1 ->
        ignore
          (State_mutator.mutate m (Swap_character_position { who; c0; c1 })));
    transform_definition =
      (fun st new_def ->
        ignore
          (State_mutator.mutate m
             (Transform_definition { state = st; new_def })));
    mutate_extension_state =
      (fun extension_id new_state ->
        ignore
          (State_mutator.mutate m
             (Mutate_extension_state { extension_id; new_state })));
    enqueue = (fun ev -> Event_batch.enqueue batch ev);
    dispatch_inline = (fun ev -> Event_batch.dispatch_inline batch ev);
    run_inline_skill =
      (fun caller sk arg -> Event_batch.run_inline_skill batch caller sk arg);
    event_boundary = (fun () -> Event_batch.settle_boundary batch);
    random_int = (fun bound -> State_mutator.random_int m bound);
    random_dice = (fun count omni -> State_mutator.random_dice m count omni);
    shuffle_list = (fun xs -> State_mutator.shuffle m xs);
    random_subset_list = (fun xs k -> State_mutator.random_subset m xs k);
  }

let create_batch ~mutator ~mode : Event_batch.t * ops_handle =
  let b = Event_batch.create ~mutator ~mode ~make_ops:make_ops_handle in
  (b, make_ops_handle b)

let create_query_ops ~mutator ~mode : ops_handle =
  let forked = State_mutator.fork_for_skill mutator ~on_notify:(fun _ -> ()) in
  let _, ops = create_batch ~mutator:forked ~mode in
  ops

(* IO-backed Immediate Operations *)

let reroll_player (mutator : State_mutator.t) (who : Player_id.t) (times : int)
    =
  let rec loop i =
    if i >= times then ()
    else
      let resp = perform_player_rpc mutator who (`Reroll_dice ()) in
      match resp with
      | `Reroll_dice dice_pb ->
          let to_reroll =
            List.map
              (fun d ->
                match Dice_type.of_proto d with
                | Some dt -> dt
                | None ->
                    raise
                      (Error.Io_error
                         (who, "Invalid unspecified dice in rerollDice")))
              dice_pb
          in
          let count = List.length to_reroll in
          notify_both mutator (fun viewer ->
              Proto.Mutation.ExposedMutation.make
                ~mutation:
                  (`Reroll_done
                     (Proto.Mutation.RerollDoneEM.make
                        ~who:(Player_id.to_int who)
                        ~count:(if Player_id.equal viewer who then count else 0)
                        ()))
                ());
          if count = 0 then ()
          else
            let p = get_player mutator.state who in
            let rem = ref p.dice in
            List.iter
              (fun dt ->
                let rec remove acc = function
                  | [] ->
                      raise
                        (Error.Io_error
                           (who, "Reroll requested dice not present in player"))
                  | x :: xs ->
                      if Dice_type.equal x dt then List.rev_append acc xs
                      else remove (x :: acc) xs
                in
                rem := remove [] !rem)
              to_reroll;
            let new_dice = State_mutator.random_dice mutator count false in
            ignore
              (State_mutator.mutate mutator
                 (Reset_dice
                    {
                      who;
                      value = !rem @ new_dice;
                      reason = Dice_roll;
                      conversion_target_hint = None;
                    }));
            State_mutator.notify mutator;
            loop (i + 1)
      | _ ->
          raise (Error.Io_error (who, "Unexpected RPC response for rerollDice"))
  in
  loop 0

let switch_hands_player (mutator : State_mutator.t) (who : Player_id.t) =
  let resp = perform_player_rpc mutator who (`Switch_hands ()) in
  match resp with
  | `Switch_hands removed_ids ->
      (match Io.verify_switch_hands_ids removed_ids with
      | Ok () -> ()
      | Error msg -> raise (Error.Io_error (who, msg)));
      let count = List.length removed_ids in
      notify_both mutator (fun _ ->
          Proto.Mutation.ExposedMutation.make
            ~mutation:
              (`Switch_hands_done
                 (Proto.Mutation.SwitchHandsDoneEM.make
                    ~who:(Player_id.to_int who) ~count ()))
            ());
      let p = get_player mutator.state who in
      let swap_in_cards =
        List.map
          (fun cid ->
            match
              List.find_opt (fun (c : entity_state) -> c.id = cid) p.hands
            with
            | Some c -> c
            | None ->
                raise
                  (Error.Io_error
                     (who, Printf.sprintf "switchHands unknown card %d" cid)))
          removed_ids
      in
      let swap_in_def_ids =
        List.map (fun (c : entity_state) -> c.definition.id) swap_in_cards
      in
      List.iter
        (fun (card : entity_state) ->
          let cur_p = get_player mutator.state who in
          let idx =
            State_mutator.step_random mutator mod (List.length cur_p.pile + 1)
          in
          ignore
            (State_mutator.mutate mutator
               (Move_entity
                  {
                    value = card;
                    from = Area_hands { who; card_id = card.id };
                    target = Area_pile { who; card_id = card.id };
                    target_index = Some idx;
                    reason = Move_switch;
                  })))
        swap_in_cards;
      let top_index = ref 0 in
      for _ = 1 to count do
        let cur_p = get_player mutator.state who in
        let pile_len = List.length cur_p.pile in
        while
          !top_index < pile_len
          && List.mem (List.nth cur_p.pile !top_index).definition.id
               swap_in_def_ids
        do
          incr top_index
        done;
        if pile_len > 0 then
          let candidate =
            if !top_index >= pile_len then List.hd cur_p.pile
            else List.nth cur_p.pile !top_index
          in
          ignore
            (State_mutator.mutate mutator
               (Move_entity
                  {
                    value = candidate;
                    from = Area_pile { who; card_id = candidate.id };
                    target = Area_hands { who; card_id = candidate.id };
                    target_index = None;
                    reason = Move_switch;
                  }))
      done;
      State_mutator.notify mutator
  | _ -> raise (Error.Io_error (who, "Unexpected RPC response for switchHands"))

let select_option_player (mutator : State_mutator.t) (who : Player_id.t)
    (prompt : string) (options : Proto.Rpc.SelectOption.t list) : int =
  let req = Proto.Rpc.SelectOptionRequest.make ~prompt ~options () in
  match perform_player_rpc mutator who (`Select_option req) with
  | `Select_option idx ->
      if idx < 0 || idx >= List.length options then
        raise (Error.Io_error (who, "Selected option not in candidates"));
      let opt = List.nth options idx in
      let title = match opt.title with Some t -> t | None -> opt.text in
      notify_both mutator (fun viewer ->
          let is_self = Player_id.equal viewer who in
          Proto.Mutation.ExposedMutation.make
            ~mutation:
              (`Select_option_done
                 (Proto.Mutation.SelectOptionDoneEM.make
                    ~who:(Player_id.to_int who)
                    ?prompt:(if is_self then Some prompt else None)
                    ?selected_index:(if is_self then Some idx else None)
                    ?selected_key:(if is_self then Some opt.key else None)
                    ~selected_title:title ?selected_image:opt.image ()))
            ());
      idx
  | _ ->
      raise (Error.Io_error (who, "Unexpected RPC response for selectOption"))

let select_card_player (mutator : State_mutator.t) (mode : Log.resolution_mode)
    (who : Player_id.t) (via : skill_info) (info : select_card_info) :
    entity_definition * queued_event_or_request list * bool =
  let defs =
    match info with
    | Select_create_hand_card cs
    | Select_create_entity cs
    | Select_play_card { cards = cs; _ } ->
        cs
  in
  let candidate_ids = List.map (fun (d : entity_definition) -> d.id) defs in
  match perform_player_rpc mutator who (`Select_card candidate_ids) with
  | `Select_card selected_id ->
      if not (List.mem selected_id candidate_ids) then
        raise (Error.Io_error (who, "Selected card not in candidates"));
      notify_both mutator (fun viewer ->
          Proto.Mutation.ExposedMutation.make
            ~mutation:
              (`Select_card_done
                 (Proto.Mutation.SelectCardDoneEM.make
                    ~who:(Player_id.to_int who)
                    ~selected_definition_id:
                      (if Player_id.equal viewer who then selected_id else 0)
                    ()))
            ());
      let def =
        match IntMap.find_opt selected_id mutator.state.data.entities with
        | Some d -> d
        | None ->
            raise
              (Error.Data_error
                 (Printf.sprintf "Unknown card definition id %d" selected_id))
      in
      let batch, ops = create_batch ~mutator ~mode in
      (match info with
      | Select_create_hand_card _ ->
          ignore (ops.create_hand_card who def default_create_entity_options)
      | Select_create_entity _ ->
          if def.entity_type <> Tags.Summon then
            raise
              (Error.Data_error "Only summon supported in Select_create_entity");
          ignore
            (ops.insert_entity_on_stage (Fresh_entity_def def)
               (Area_summons who) via default_insert_entity_options)
      | Select_play_card { target; _ } -> (
          match
            ops.create_hand_card who def ~for_immediate_play:true
              default_create_entity_options
          with
          | None -> ()
          | Some card ->
              ops.enqueue
                (Queued_request
                   (Req_play_card
                      { request_by = via; who; card; target; via_select = true }))
          ));
      let evs, caused_defeat = Event_batch.finish_events batch in
      (def, evs, caused_defeat)
  | _ -> raise (Error.Io_error (who, "Unexpected RPC response for selectCard"))

let choose_active_players (mutator : State_mutator.t)
    (players : Player_id.t list) : character_state list =
  let choices =
    List.map
      (fun who ->
        let p = get_player mutator.state who in
        let candidate_ids =
          p.characters
          |> List.filter (fun (ch : character_state) ->
              get_var_or_zero "alive" (St_character ch) = 1
              && ch.id <> p.active_character_id)
          |> List.map (fun (ch : character_state) -> ch.id)
        in
        if candidate_ids = [] then
          raise
            (Error.Core_internal_error
               (Printf.sprintf
                  "No available candidate active character for player %d"
                  (Player_id.to_int who)));
        match perform_player_rpc mutator who (`Choose_active candidate_ids) with
        | `Choose_active active_id -> (
            if not (List.mem active_id candidate_ids) then
              raise
                (Error.Io_error
                   ( who,
                     Printf.sprintf "Invalid active character id %d" active_id
                   ));
            match Core_utils.get_entity_by_id mutator.state active_id with
            | St_character ch -> (who, ch)
            | _ -> raise (Error.Io_error (who, "Chosen id is not a character")))
        | _ ->
            raise
              (Error.Io_error (who, "Unexpected RPC response for chooseActive")))
      players
  in
  let ems =
    List.map
      (fun (who, (ch : character_state)) ->
        Proto.Mutation.ExposedMutation.make
          ~mutation:
            (`Choose_active_done
               (Proto.Mutation.ChooseActiveDoneEM.make
                  ~who:(Player_id.to_int who) ~character_id:ch.id
                  ~character_definition_id:ch.definition.id ()))
          ())
      choices
  in
  State_mutator.notify mutator ~exposed_mutations:ems;
  List.map snd choices
