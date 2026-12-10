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

let frozen_id = 106
let crystallize_id = 111
let burning_flame_id = 115
let dendro_core_id = 116
let catalyzing_field_id = 117
let thundercloud_id = 205
let lunar_symphony_id = 211

let make_reaction_skill (reaction : Reaction.t)
    (fn : Skill_context.t -> modify_reaction_arg -> unit) : skill_definition =
  {
    id = Reaction.to_int reaction;
    owner_type = Owner_character;
    skill_type = None;
    trigger_on = Trigger_inline Ev_modify_reaction;
    initiative_config = None;
    usage_per_round_var_name = None;
    filter = (fun _ _ _ -> true);
    action =
      (fun ops skill_info arg ->
        match arg with
        | Arg_modify_reaction rx_arg ->
            let ctx =
              Skill_context.create ~called_from_reaction:(Some reaction) ops
                skill_info arg
            in
            fn ctx rx_arg
        | _ -> ());
  }

let standby_chars_of (where : Query_ast.who_spec) (target_id : int) :
    Query_ast.query =
  let open Query_ast.Dsl in
  let side =
    match where with
    | Query_ast.My -> empty_builder |> my |> character
    | Query_ast.Opp -> empty_builder |> opp |> character
  in
  q (side |> exclude (empty_builder |> id target_id))

let get_reaction_skill (reaction : Reaction.t) : skill_definition option =
  match reaction with
  | Melt | Vaporize -> None
  | Overloaded ->
      Some
        (make_reaction_skill Overloaded (fun c rx ->
             let target = rx.mrx_info.target in
             let p =
               get_player (Skill_context.state c)
                 (area_who (c.ops.get_entity_area target.id))
             in
             if p.active_character_id = target.id then
               let open Query_ast.Dsl in
               let next_q =
                 match rx.mrx_where with
                 | Query_ast.My -> q (empty_builder |> my |> next)
                 | Query_ast.Opp -> q (empty_builder |> opp |> next)
               in
               Skill_context.switch_active c next_q))
  | Superconduct | ElectroCharged ->
      Some
        (make_reaction_skill reaction (fun c rx ->
             if Option.is_some rx.mrx_info.from_damage then
               let target_q =
                 standby_chars_of rx.mrx_where rx.mrx_info.target.id
               in
               Skill_context.damage c ~target:target_q Piercing 1))
  | Frozen ->
      Some
        (make_reaction_skill Frozen (fun c rx ->
             let open Query_ast.Dsl in
             ignore
               (Skill_context.character_status c frozen_id
                  (q (empty_builder |> id rx.mrx_info.target.id)))))
  | SwirlCryo ->
      Some
        (make_reaction_skill SwirlCryo (fun c rx ->
             let target_q =
               standby_chars_of rx.mrx_where rx.mrx_info.target.id
             in
             Skill_context.damage c ~target:target_q Cryo 1))
  | SwirlHydro ->
      Some
        (make_reaction_skill SwirlHydro (fun c rx ->
             let target_q =
               standby_chars_of rx.mrx_where rx.mrx_info.target.id
             in
             Skill_context.damage c ~target:target_q Hydro 1))
  | SwirlPyro ->
      Some
        (make_reaction_skill SwirlPyro (fun c rx ->
             let target_q =
               standby_chars_of rx.mrx_where rx.mrx_info.target.id
             in
             Skill_context.damage c ~target:target_q Pyro 1))
  | SwirlElectro ->
      Some
        (make_reaction_skill SwirlElectro (fun c rx ->
             let target_q =
               standby_chars_of rx.mrx_where rx.mrx_info.target.id
             in
             Skill_context.damage c ~target:target_q Electro 1))
  | CrystallizeCryo | CrystallizeHydro | CrystallizePyro | CrystallizeElectro ->
      Some
        (make_reaction_skill reaction (fun c rx ->
             ignore
               (Skill_context.combat_status c ~who:rx.mrx_here crystallize_id)))
  | Burning ->
      Some
        (make_reaction_skill Burning (fun c rx ->
             ignore (Skill_context.summon c ~who:rx.mrx_here burning_flame_id)))
  | Bloom ->
      Some
        (make_reaction_skill Bloom (fun c rx ->
             ignore
               (Skill_context.combat_status c ~who:rx.mrx_here dendro_core_id)))
  | Quicken ->
      Some
        (make_reaction_skill Quicken (fun c rx ->
             ignore
               (Skill_context.combat_status c ~who:rx.mrx_here
                  catalyzing_field_id)))
  | LunarElectroCharged ->
      Some
        (make_reaction_skill LunarElectroCharged (fun c rx ->
             ignore (Skill_context.summon c ~who:rx.mrx_here thundercloud_id)))
  | LunarBloom ->
      Some
        (make_reaction_skill LunarBloom (fun c rx ->
             let query =
               match rx.mrx_here with
               | Query_ast.My -> Query_ast.Dsl.Macros.my_hands_not_free
               | Query_ast.Opp -> Query_ast.Dsl.Macros.opp_hands_not_free
             in
             let hands = Skill_context.query_entities c query in
             if hands <> [] then
               let picked = Skill_context.random_choice c hands in
               let open Query_ast.Dsl in
               if IntMap.mem 206 (Skill_context.state c).data.attachments then
                 ignore
                   (Skill_context.create_attachment c 206
                      (q (empty_builder |> id picked.id)))))
  | LunarCrystallizeHydro ->
      Some
        (make_reaction_skill LunarCrystallizeHydro (fun c rx ->
             ignore
               (Skill_context.create_hand_card c ~who:rx.mrx_here
                  lunar_symphony_id)))
