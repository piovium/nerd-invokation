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
open Nerd_core

let%expect_test "deterministic seeded sample duel snapshot" =
  let cfg = { (Core_types.default_game_config ()) with random_seed = 42 } in
  let init =
    Game.create_initial_state ~config:cfg ~data:Sample_cards.sample_data
      (Sample_cards.sample_deck_p0, Sample_cards.sample_deck_p1)
  in
  let player_configs =
    ( { Game.always_omni = true; allow_tuning_any_dice = true },
      { Game.always_omni = true; allow_tuning_any_dice = true } )
  in
  let action_count = ref 0 in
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
            incr action_count;
            let indexed = List.mapi (fun i a -> (i, a)) actions in
            let valid =
              List.filter
                (fun (_, (a : Proto.Rpc.Action.t)) ->
                  a.validity = ACTION_VALIDITY_VALID)
                indexed
            in
            let idx, act =
              match
                List.filter
                  (fun (_, (a : Proto.Rpc.Action.t)) ->
                    match a.action with `Use_skill _ -> true | _ -> false)
                  valid
              with
              | _ :: _ as sks -> List.hd (List.rev sks)
              | [] -> List.hd valid
            in
            `Action
              (Proto.Rpc.ActionResponse.make ~chosen_action_index:idx
                 ~used_dice:act.auto_selected_dice ())
        | `not_set -> `not_set)
      init
  in
  let hp_list (p : Core_types.player_state) =
    List.map
      (fun ch -> Core_types.get_var_or_zero "health" (St_character ch))
      p.characters
  in
  let p0, p1 = final_st.players in
  let s_hp xs = String.concat "," (List.map string_of_int xs) in
  Printf.printf "phase=%s round=%d winner=%d actions=%d p0=[%s] p1=[%s]\n"
    (Core_types.phase_type_to_string final_st.phase)
    final_st.round_number
    (match winner with Some w -> Player_id.to_int w | None -> -1)
    !action_count
    (s_hp (hp_list p0))
    (s_hp (hp_list p1));
  [%expect
    {| phase=gameEnd round=5 winner=1 actions=60 p0=[0,0,0] p1=[0,6,1] |}]
