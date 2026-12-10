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
module DiceSet = Dice.DiceSet
open Nerd_core

let dice_testable = Alcotest.testable Dice_type.pp Dice_type.equal

let make_char_def ?(tags = []) id : Core_types.character_definition =
  {
    id;
    version = Version.default_version_info;
    tags;
    var_configs =
      Core_types.StrMap.of_list
        [
          ("health", Tags.create_variable 10);
          ("maxHealth", Tags.create_variable 10);
          ("energy", Tags.create_variable 0);
          ("maxEnergy", Tags.create_variable 2);
          ("aura", Tags.create_variable 0);
          ("alive", Tags.create_variable 1);
        ];
    skills = [];
    associated_nightsouls_blessing = None;
    enabled_lunar_reactions = [];
    special_energy = None;
  }

let make_char id element ?(alive = 1) ?(health = 10) ?(energy = 0)
    ?(entities = []) () : Core_types.character_state =
  {
    id = -id;
    definition = make_char_def ~tags:[ Element element ] (1100 + id);
    entities;
    variables =
      Core_types.StrMap.of_list
        [
          ("health", health);
          ("maxHealth", 10);
          ("energy", energy);
          ("maxEnergy", 2);
          ("aura", 0);
          ("alive", alive);
        ];
  }

let make_card_def ?(entity_type = Tags.Event_card) ?(cost = []) ?(tags = []) id
    : Core_types.entity_definition =
  let req = Dice_requirement.of_list cost in
  let play_skill : Core_types.skill_definition =
    {
      id = id * 10;
      owner_type = Owner_entity entity_type;
      skill_type = Some Play_card;
      trigger_on = Trigger_initiative;
      initiative_config =
        Some
          {
            required_cost = req;
            computed_cost_size = Dice_requirement.cost_size req;
            computed_dice_cost_size = Dice_requirement.dice_cost_size req;
            get_target = (fun _ _ -> [ { targets = [] } ]);
            gain_energy = false;
            should_fast = true;
            always_charged = false;
            always_plunging = false;
            hidden = false;
            omit_events = false;
          };
      usage_per_round_var_name = None;
      action = (fun _ _ _ -> ());
      filter = (fun _ _ _ -> true);
    }
  in
  {
    id;
    entity_type;
    version = Version.default_version_info;
    obtainable = true;
    visible_var_name = Some "usage";
    tags;
    hint_text = None;
    disable_tuning = false;
    var_configs =
      Core_types.StrMap.of_list [ ("usage", Tags.create_variable 1) ];
    dispose_when_usage_is_zero = true;
    dispose_on_master_defeated = true;
    conflict_with = None;
    skills = [ play_skill ];
    description_dictionary = [];
  }

let make_player ?(who = Player_id.P0) ?(characters = []) ?(hands = [])
    ?(pile = []) ?(initial_pile = []) ?(summons = []) ?(supports = [])
    ?(combat_statuses = []) ?(dice = []) ?(active_character_id = -1) () :
    Core_types.player_state =
  {
    who;
    initial_pile;
    pile;
    active_character_id;
    hands;
    characters;
    combat_statuses;
    supports;
    summons;
    dice;
    declared_end = false;
    has_defeated = false;
    can_charged = false;
    legend_used = false;
    skip_next_turn = false;
    defeated_switching = false;
    plunging_status = Plunging_none;
    round_skill_log = Core_types.IntMap.empty;
    phase_damage_log = [];
    phase_reaction_log = [];
    removed_entities = [];
  }

let make_game_state p0 p1 : Core_types.game_state =
  {
    data =
      {
        extensions = Core_types.IntMap.empty;
        characters = Core_types.IntMap.empty;
        entities = Core_types.IntMap.empty;
        attachments = Core_types.IntMap.empty;
      };
    config = Core_types.default_game_config ();
    version_behavior = Core_types.get_version_behavior Version.current_version;
    iterators = { random = 12345; id = -500000 };
    phase = Action;
    prev_phase = Some Roll;
    round_number = 1;
    current_turn = P0;
    winner = None;
    players = (p0, p1);
    extensions = [];
  }

let test_proto_roundtrip () =
  let req =
    Proto.Rpc.Request.make
      ~request:
        (`Choose_active
           (Proto.Rpc.ChooseActiveRequest.make ~candidate_ids:[ -1; -2; -3 ] ()))
      ()
  in
  let bytes = encode_to_bytes Proto.Rpc.Request.to_proto req in
  (match decode_from_bytes Proto.Rpc.Request.from_proto bytes with
  | Error e -> Alcotest.fail e
  | Ok decoded -> (
      match decoded with
      | `Choose_active candidate_ids ->
          Alcotest.(check (list int))
            "candidate_ids" [ -1; -2; -3 ] candidate_ids
      | _ -> Alcotest.fail "wrong oneof case"));
  let notif =
    Proto.Notification.Notification.make
      ~state:(Proto.State.State.make ~round_number:2 ~current_turn:1 ())
      ~mutation:
        [
          Proto.Mutation.ExposedMutation.make
            ~mutation:(`Step_round (Proto.Mutation.StepRoundEM.make ()))
            ();
        ]
      ()
  in
  let s = encode_to_string Proto.Notification.Notification.to_proto notif in
  match decode_from_string Proto.Notification.Notification.from_proto s with
  | Error e -> Alcotest.fail e
  | Ok n2 ->
      Alcotest.(check int) "round_number" 2 (Option.get n2.state).round_number;
      Alcotest.(check int) "mutation count" 1 (List.length n2.mutation)

let test_random () =
  let seed = Random.random_seed () in
  Alcotest.(check bool) "seed >= 0" true (seed >= 0);
  Alcotest.(check bool) "seed < M" true (seed < 2147483647);
  let x = ref 3553 in
  for _ = 1 to 5 do
    x := Random.next_random !x
  done;
  Alcotest.(check int) "5 steps from 3553" 314840640 !x

let test_dice_utils () =
  let p =
    make_player
      ~characters:
        [
          make_char 1 Electro ();
          make_char 2 Dendro ();
          make_char 3 Pyro ~alive:0 ();
        ]
      ()
  in
  let expected_sorted =
    Dice_type.[ Omni; Electro; Electro; Dendro; Pyro; Pyro; Cryo; Hydro; Anemo ]
  in
  let shuffled =
    Dice_type.[ Anemo; Hydro; Pyro; Electro; Omni; Cryo; Dendro; Pyro; Electro ]
  in
  Alcotest.(check (list dice_testable))
    "sort_dice" expected_sorted
    (Core_utils.sort_dice p shuffled);
  let p_with_dice = { p with dice = expected_sorted } in
  Alcotest.(check (list dice_testable))
    "convert 1"
    Dice_type.[ Omni; Electro; Electro; Dendro; Pyro; Pyro; Hydro; Geo; Anemo ]
    (Core_utils.compute_convert_dice p_with_dice Geo (`Count 1));
  Alcotest.(check (list dice_testable))
    "convert 3 protect target"
    Dice_type.
      [ Omni; Electro; Electro; Dendro; Anemo; Anemo; Anemo; Anemo; Pyro ]
    (Core_utils.compute_convert_dice p_with_dice Anemo (`Count 3));
  let choose req dice useful target disallow =
    Dice.choose_dice_value
      ~required:(Dice_requirement.of_list req)
      ~dice ~useful_dice:(DiceSet.of_list useful)
      ~target_dice:(DiceSet.of_list target)
      ~disallow_dice:(DiceSet.of_list disallow)
  in
  Alcotest.(check (list dice_testable))
    "2 aligned useless" [ Pyro; Pyro ]
    (choose
       [ (Aligned, 2) ]
       [
         Omni;
         Electro;
         Electro;
         Dendro;
         Geo;
         Geo;
         Geo;
         Pyro;
         Pyro;
         Cryo;
         Hydro;
         Anemo;
       ]
       [ Electro; Dendro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "2 aligned standby" [ Dendro; Dendro ]
    (choose
       [ (Aligned, 2) ]
       [ Electro; Electro; Dendro; Dendro; Dendro; Pyro; Cryo ]
       [ Electro; Dendro; Pyro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "3 aligned active"
    [ Electro; Electro; Electro ]
    (choose
       [ (Aligned, 3) ]
       [
         Omni; Electro; Electro; Electro; Dendro; Pyro; Pyro; Cryo; Hydro; Anemo;
       ]
       [ Electro; Dendro; Pyro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "3 aligned with omni" [ Cryo; Omni; Omni ]
    (choose
       [ (Aligned, 3) ]
       [
         Omni;
         Omni;
         Electro;
         Electro;
         Dendro;
         Geo;
         Pyro;
         Pyro;
         Cryo;
         Hydro;
         Anemo;
       ]
       [ Electro; Dendro; Pyro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "3 specific with omni" [ Omni; Omni; Omni ]
    (choose
       [ (Cryo, 3) ]
       [
         Omni;
         Omni;
         Omni;
         Electro;
         Electro;
         Dendro;
         Geo;
         Pyro;
         Pyro;
         Hydro;
         Anemo;
       ]
       [ Electro; Dendro; Pyro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "1 electro 2 void" [ Electro; Pyro; Pyro ]
    (choose
       [ (Electro, 1); (Void, 2) ]
       [ Pyro; Pyro; Electro ] [ Pyro ] [ Pyro ] []);
  Alcotest.(check (list dice_testable))
    "3 void" [ Cryo; Anemo; Dendro ]
    (choose
       [ (Void, 3) ]
       [ Omni; Omni; Electro; Electro; Dendro; Pyro; Pyro; Cryo; Anemo ]
       [ Electro; Dendro; Pyro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "0 cost" []
    (choose [] [ Omni; Electro ] [ Electro ] [ Electro ] []);
  (* Unable to pay *)
  Alcotest.(check (list dice_testable))
    "3 aligned insufficient" []
    (choose
       [ (Aligned, 3) ]
       [ Omni; Electro; Dendro; Pyro; Cryo; Hydro ]
       [ Electro; Dendro; Pyro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "3 specific insufficient" []
    (choose
       [ (Cryo, 3) ]
       [ Omni; Electro; Electro; Pyro; Pyro; Cryo; Hydro ]
       [ Electro; Dendro; Pyro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "3 void insufficient" []
    (choose
       [ (Void, 3) ]
       [ Omni; Anemo ] [ Electro; Dendro; Pyro ] [ Electro ] []);
  Alcotest.(check (list dice_testable))
    "tuning insufficient" []
    (choose
       [ (Void, 1) ]
       [ Omni; Omni; Electro; Electro ]
       [ Electro; Dendro; Pyro ] [ Electro ] [ Omni; Electro ]);
  (* check_dice *)
  Alcotest.(check bool)
    "check_dice aligned + omni" true
    (Dice.check_dice
       ~required:(Dice_requirement.of_list [ (Aligned, 3) ])
       [ Cryo; Omni; Cryo ]);
  Alcotest.(check bool)
    "check_dice aligned mixed fails" false
    (Dice.check_dice
       ~required:(Dice_requirement.of_list [ (Aligned, 3) ])
       [ Cryo; Pyro; Omni ]);
  (* to_sorted_by *)
  Alcotest.(check (list string))
    "to_sorted_by multi-key"
    [ "fox"; "the"; "brown"; "quick" ]
    (Nerd_utils.to_sorted_by [ "the"; "quick"; "brown"; "fox" ] (fun s ->
         [ float_of_int (String.length s); float_of_int (Char.code s.[0]) ]))

let test_version () =
  let candidates : (int * Version.version_info) list =
    [
      (999, Official { predicate = Since; version = V3_5_0 });
      (400, Official { predicate = Until; version = V4_0_0 });
      (410, Official { predicate = Until; version = V4_1_0 });
    ]
  in
  let resolve base =
    Version.resolve_official_version snd candidates base |> Option.map fst
  in
  Alcotest.(check (option int)) "v3.3.0" None (resolve V3_3_0);
  Alcotest.(check (option int)) "v3.5.0" (Some 400) (resolve V3_5_0);
  Alcotest.(check (option int)) "v4.0.0" (Some 400) (resolve V4_0_0);
  Alcotest.(check (option int)) "v4.1.0" (Some 410) (resolve V4_1_0);
  Alcotest.(check (option int)) "v4.2.0" (Some 999) (resolve V4_2_0);
  let vmap =
    Version.build_official_version_map ~base_version:V4_2_0
      ~versions:[ (1, Version.V3_5_0) ]
      ~dependencies:
        [
          { id = 1; dependencies = [ 2; 4 ] };
          { id = 2; dependencies = [ 3 ] };
          { id = 4; dependencies = [ 3 ] };
        ]
      ()
  in
  Alcotest.(check bool)
    "propagated id 3 = v3.5.0" true
    (Version.IntMap.find_opt 3 vmap.overrides = Some V3_5_0);
  let conflict_raised =
    try
      ignore
        (Version.build_official_version_map ~base_version:V3_5_0
           ~versions:[ (1, Version.V3_5_0); (2, Version.V4_2_0) ]
           ~dependencies:
             [
               { id = 1; dependencies = [ 3 ] };
               { id = 2; dependencies = [ 3 ] };
             ]
           ());
      false
    with Failure msg ->
      String.starts_with
        ~prefix:"Entity 3 has conflicting propagated versions: v3.5.0 vs v4.2.0"
        msg
  in
  Alcotest.(check bool) "conflicting propagation throws" true conflict_raised

let test_s_expr () =
  let example =
    {|
; This is a complex example S-expression
{ config
  (port 8080)
  (host "api.example.com") ; a JSON string for the host
  (enabled true)  ; booleans are just identifiers
  (retry-delays [100 500 1000 -2.5e2])
  (features ["feature-a" "feature-b"])
  (metadata { 
    :version "1.2.3"
    :author "gemini" 
  })
}|}
  in
  let parsed = S_expr.parse example in
  let expected =
    S_expr.List
      [
        Str "config";
        List [ Str "port"; Num 8080. ];
        List [ Str "host"; Str "api.example.com" ];
        List [ Str "enabled"; Str "true" ];
        List
          [
            Str "retry-delays";
            List [ Num 100.; Num 500.; Num 1000.; Num (-250.) ];
          ];
        List [ Str "features"; List [ Str "feature-a"; Str "feature-b" ] ];
        List
          [
            Str "metadata";
            List [ Str ":version"; Str "1.2.3"; Str ":author"; Str "gemini" ];
          ];
      ]
  in
  Alcotest.(check bool) "complex sexpr" true (S_expr.equal parsed expected);
  Alcotest.(check bool) "bare +" true (S_expr.parse "+" = Str "+");
  Alcotest.(check bool) "bare -" true (S_expr.parse "-" = Str "-");
  Alcotest.(check bool)
    "escaped backslash" true
    (S_expr.parse {|"foo\\"|} = Str {|foo\|});
  Alcotest.(check bool)
    "escaped quote & backslash" true
    (S_expr.parse {|"foo\\\"bar"|} = Str {|foo\"bar|});
  let bad_throws input =
    try
      ignore (S_expr.parse input);
      false
    with Failure _ -> true
  in
  Alcotest.(check bool) "unclosed (" true (bad_throws "(foo (bar)");
  Alcotest.(check bool) "mismatched [)" true (bad_throws "[foo)");
  Alcotest.(check bool) "invalid 1.2.3" true (bad_throws "1.2.3");
  Alcotest.(check bool) "invalid -1f" true (bad_throws "-1f")

let test_query () =
  let open Query_ast.Dsl in
  let q1 =
    q (empty_builder |> my |> hand |> exclude (with_ (empty_builder |> def 206)))
  in
  Alcotest.(check string)
    "exclude with"
    "(exclude (intersection (defeated ignore)\n\
    \                       (who my)\n\
    \                       (area hands true))\n\
    \         (with (intersection (defeated ignore)\n\
    \                             (definition 206))))"
    (S_expr.pretty_stringify (Query_ast.to_sexpr q1));
  let q2 =
    empty_builder |> my |> character
    |> order_by ~limit:1 [ Order_expr (Sub (Var "health", Var "maxHealth")) ]
  in
  Alcotest.(check string)
    "orderBy limit"
    "(orderBy (intersection (defeated ignore)\n\
    \                       (who my)\n\
    \                       (area characters true))\n\
    \         [(expr (- health maxHealth))]\n\
    \         1)"
    (S_expr.pretty_stringify (Query_ast.to_sexpr q2));
  (* Runtime evaluation *)
  let att_def : Core_types.attachment_definition =
    {
      id = 206;
      version = Version.default_version_info;
      tags = [ Conductive ];
      visible_var_name = None;
      var_configs = Core_types.StrMap.empty;
      description_dictionary = [];
      skills = [];
      modifications = (fun _ _ -> [ Decrease_card_cost 1 ]);
    }
  in
  let att : Core_types.attachment_state =
    { id = -900; definition = att_def; variables = Core_types.StrMap.empty }
  in
  let card1 : Core_types.entity_state =
    {
      id = -101;
      definition = make_card_def ~cost:[ (Pyro, 3) ] 331101;
      entry_status = Settled;
      variables = Core_types.StrMap.empty;
      attachments = [ att ];
    }
  in
  let card2 : Core_types.entity_state =
    {
      id = -102;
      definition = make_card_def ~cost:[ (Aligned, 0) ] 331102;
      entry_status = Settled;
      variables = Core_types.StrMap.empty;
      attachments = [];
    }
  in
  let p0 =
    make_player ~who:P0
      ~characters:
        [
          make_char 1 Pyro ~health:5 ();
          make_char 2 Hydro ~alive:0 ~health:0 ();
          make_char 3 Electro ~health:8 ();
        ]
      ~hands:[ card1 ] ~pile:[ card2 ] ~active_character_id:(-1) ()
  in
  let p1 =
    make_player ~who:P1
      ~characters:
        [ make_char 11 Cryo ~health:9 (); make_char 12 Dendro ~health:4 () ]
      ~active_character_id:(-11) ()
  in
  let state = make_game_state p0 p1 in
  (* next skips defeated char -2, lands on -3 *)
  let next_res =
    Query_eval.run_query state P0 (q (empty_builder |> my |> next))
  in
  Alcotest.(check (list int))
    "my.next skips defeated" [ -3 ]
    (List.map Core_types.any_id next_res);
  (* minHealth macro selects -3 (health 8) vs -1 (health 5) -> -1 *)
  let min_res = Query_eval.run_query state P0 Macros.my_min_health in
  Alcotest.(check (list int))
    "myMinHealth" [ -1 ]
    (List.map Core_types.any_id min_res);
  (* handsNotFree matches card1 (cost 3 - 1 = 2 > 0) *)
  let hands_not_free = Query_eval.run_query state P0 Macros.my_hands_not_free in
  Alcotest.(check (list int))
    "myHandsNotFree" [ -101 ]
    (List.map Core_types.any_id hands_not_free);
  (* exclude with(def 206) removes card1 *)
  let excl_res = Query_eval.run_query state P0 q1 in
  Alcotest.(check (list int))
    "exclude with 206" []
    (List.map Core_types.any_id excl_res);
  (* recentOppFrom: char 3 (index 2 on P0) vs P1 [11 (0), 12 (1)] -> wraps to 11 at index 2 -> dist 0 *)
  let recent =
    Query_eval.run_query state P0
      (q (recent_opp_from (empty_builder |> my |> id (-3))))
  in
  Alcotest.(check (list int))
    "recentOppFrom wraps" [ -11 ]
    (List.map Core_types.any_id recent)

let test_reaction_and_io () =
  let aura, rx =
    Reaction.get_reaction ~damage_type:Pyro ~target_aura:CryoDendro
      ~enabled_lunar_reactions:[]
  in
  Alcotest.(check bool)
    "CryoDendro + Pyro -> Dendro, Melt" true
    (Aura.equal aura Dendro && rx = Some Melt);
  let _, lunar_rx =
    Reaction.get_reaction ~damage_type:Electro ~target_aura:Hydro
      ~enabled_lunar_reactions:[ LunarElectroCharged ]
  in
  Alcotest.(check bool)
    "Lunar EC remapping" true
    (lunar_rx = Some LunarElectroCharged);
  (* IO hiding check *)
  let secret_card : Core_types.entity_state =
    {
      id = -200;
      definition = make_card_def ~cost:[ (Legend, 1) ] 330001;
      entry_status = Settled;
      variables = Core_types.StrMap.empty;
      attachments = [];
    }
  in
  let p0 =
    make_player ~who:P0
      ~characters:[ make_char 1 Pyro () ]
      ~hands:[ secret_card ] ~dice:[ Omni; Pyro ] ~active_character_id:(-1) ()
  in
  let p1 =
    make_player ~who:P1
      ~characters:[ make_char 2 Hydro () ]
      ~hands:[ { secret_card with id = -201 } ]
      ~dice:[ Hydro ] ~active_character_id:(-2) ()
  in
  let state = make_game_state p0 p1 in
  let pb_p0 = Io.expose_state P0 state in
  let view_p0 = List.nth pb_p0.player 0 in
  let view_p1 = List.nth pb_p0.player 1 in
  Alcotest.(check int)
    "P0 sees own hand card def" 330001 (List.hd view_p0.hand_card).definition_id;
  Alcotest.(check int)
    "P0 hand legend prepends Aligned:0" 2
    (List.length (List.hd view_p0.hand_card).definition_cost);
  Alcotest.(check int)
    "P0 sees P1 hand card masked to 0" 0
    (List.hd view_p1.hand_card).definition_id;
  Alcotest.(check bool)
    "P0 sees P1 dice masked" true
    (List.hd view_p1.dice = Proto.Enums.DiceType.DICE_TYPE_UNSPECIFIED)

let () =
  Alcotest.run "m1"
    [
      ("proto", [ Alcotest.test_case "roundtrip" `Quick test_proto_roundtrip ]);
      ("random", [ Alcotest.test_case "minstd" `Quick test_random ]);
      ( "dice",
        [
          Alcotest.test_case "sort/convert/choose/check" `Quick test_dice_utils;
        ] );
      ("version", [ Alcotest.test_case "resolve/propagate" `Quick test_version ]);
      ("s_expr", [ Alcotest.test_case "parse/stringify" `Quick test_s_expr ]);
      ("query", [ Alcotest.test_case "dsl/eval" `Quick test_query ]);
      ( "reaction_io",
        [ Alcotest.test_case "reaction/expose" `Quick test_reaction_and_io ] );
    ]
