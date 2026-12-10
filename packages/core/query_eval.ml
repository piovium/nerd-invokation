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
open Query_ast
module IntMap = CCMap.Make (Int)
module IntSet = CCSet.Make (Int)

type entry = { state : any_state; area : entity_area; index : int }

type env = {
  game_state : game_state;
  who : Player_id.t;
  all_entities : entry list;
  entity_map : entry IntMap.t;
  characters : entry list;
  entities_on_characters : entry list;
  attachables : entry list;
  attachments : entry list;
}

let build_env (game_state : game_state) (who : Player_id.t) : env =
  let raw =
    Core_utils.get_all_entities_with_area ~incl_removed:false game_state
  in
  let all_entities =
    List.mapi (fun index (state, area) -> { state; area; index }) raw
  in
  let entity_map =
    List.fold_left
      (fun acc e -> IntMap.add (any_id e.state) e acc)
      IntMap.empty all_entities
  in
  let characters =
    List.filter
      (fun e -> match e.state with St_character _ -> true | _ -> false)
      all_entities
  in
  let entities_on_characters =
    List.filter
      (fun e ->
        match (e.state, e.area) with
        | St_character _, _ -> false
        | _, Area_characters _ -> true
        | _ -> false)
      all_entities
  in
  let attachables =
    List.filter
      (fun e ->
        match e.area with Area_hands _ | Area_pile _ -> true | _ -> false)
      all_entities
  in
  let attachments =
    List.filter
      (fun e -> match e.state with St_attachment _ -> true | _ -> false)
      all_entities
  in
  {
    game_state;
    who;
    all_entities;
    entity_map;
    characters;
    entities_on_characters;
    attachables;
    attachments;
  }

let eval_num_expr (env : env) (entry : entry) (expr : num_expr) : float =
  let rec eval = function
    | Var name -> (
        match StrMap.find_opt name (any_variables entry.state) with
        | Some v -> float_of_int v
        | None -> Float.nan)
    | Const f -> f
    | Special_dice_cost -> (
        match entry.state with
        | St_entity ent -> (
            match ent.definition.entity_type with
            | Equipment | Support | Event_card ->
                float_of_int
                  (Core_utils.dice_cost_size_of_card env.game_state ent)
            | _ -> Float.nan)
        | _ -> Float.nan)
    | Special_in_initial_pile -> (
        match entry.state with
        | St_entity ent -> (
            match ent.definition.entity_type with
            | Equipment | Support | Event_card ->
                let p = get_player env.game_state (area_who entry.area) in
                let in_init =
                  List.exists
                    (fun (c : entity_definition) -> c.id = ent.definition.id)
                    p.initial_pile
                in
                if in_init then 1. else 0.
            | _ -> Float.nan)
        | _ -> Float.nan)
    | Add xs -> List.fold_left (fun acc x -> acc +. eval x) 0. xs
    | Mul xs -> List.fold_left (fun acc x -> acc *. eval x) 1. xs
    | Neg x -> -.eval x
    | Sub (a, b) -> eval a -. eval b
    | Recip x -> 1. /. eval x
    | Div (a, b) -> eval a /. eval b
    | Mod (a, b) -> Float.rem (eval a) (eval b)
    | Min xs ->
        List.fold_left
          (fun acc x ->
            let v = eval x in
            if Float.is_nan acc || Float.is_nan v then Float.nan
            else Float.min acc v)
          Float.infinity xs
    | Max xs ->
        List.fold_left
          (fun acc x ->
            let v = eval x in
            if Float.is_nan acc || Float.is_nan v then Float.nan
            else Float.max acc v)
          Float.neg_infinity xs
  in
  eval expr

let is_truthy f = f <> 0. && not (Float.is_nan f)

let eval_bool_expr (env : env) (entry : entry) (expr : bool_expr) : float =
  let rec eval = function
    | Not_b b -> if is_truthy (eval b) then 0. else 1.
    | And_b bs ->
        if List.for_all (fun b -> is_truthy (eval b)) bs then 1. else 0.
    | Or_b bs -> if List.exists (fun b -> is_truthy (eval b)) bs then 1. else 0.
    | Cmp (op, a, b) ->
        let va = eval_num_expr env entry a in
        let vb = eval_num_expr env entry b in
        let ok =
          match op with
          | Gt -> va > vb
          | Ge -> va >= vb
          | Eq -> va = vb
          | Le -> va <= vb
          | Lt -> va < vb
          | Ne -> va <> vb
        in
        if ok then 1. else 0.
  in
  eval expr

let satisfy_area (kind : area_kind) (by_path : bool) (e : entry) : bool =
  let area_match =
    match (kind, e.area) with
    | Area_characters, Area_characters _ -> true
    | Area_combat_statuses, Area_combat_statuses _ -> true
    | Area_summons, Area_summons _ -> true
    | Area_supports, Area_supports _ -> true
    | Area_hands, Area_hands _ -> true
    | Area_pile, Area_pile _ -> true
    | _ -> false
  in
  if not area_match then false
  else if not by_path then true
  else
    match (kind, e.state) with
    | Area_characters, St_character _ -> true
    | Area_characters, _ -> false
    | (Area_hands | Area_pile), St_attachment _ -> false
    | _ -> true

let satisfy_position (env : env) (pos : position_spec) (e : entry) : bool =
  match e.state with
  | St_character ch -> (
      let p = get_player env.game_state (area_who e.area) in
      let is_active = p.active_character_id = ch.id in
      match pos with
      | Active -> is_active
      | Standby -> not is_active
      | Next | Prev ->
          if is_active then false
          else
            let dx = if pos = Next then 1 else -1 in
            let len = List.length p.characters in
            if len = 0 then false
            else
              let active_idx = Core_utils.get_active_character_index p in
              let rec step steps idx =
                if steps > len then false
                else
                  let next_idx = (((idx + dx) mod len) + len) mod len in
                  let candidate = List.nth p.characters next_idx in
                  if get_var_or_zero "alive" (St_character candidate) = 0 then
                    step (steps + 1) next_idx
                  else candidate.id = ch.id
              in
              step 0 active_idx)
  | _ -> false

let dedup_entries (xs : entry list) : entry list =
  let seen = ref IntSet.empty in
  List.filter
    (fun e ->
      let id = any_id e.state in
      if IntSet.mem id !seen then false
      else (
        seen := IntSet.add id !seen;
        true))
    xs

let intersect_entries (a : entry list) (b : entry list) : entry list =
  let b_ids =
    List.fold_left (fun s e -> IntSet.add (any_id e.state) s) IntSet.empty b
  in
  List.filter (fun e -> IntSet.mem (any_id e.state) b_ids) a

let subtract_entries (a : entry list) (b : entry list) : entry list =
  let b_ids =
    List.fold_left (fun s e -> IntSet.add (any_id e.state) s) IntSet.empty b
  in
  List.filter (fun e -> not (IntSet.mem (any_id e.state) b_ids)) a

let rec eval_unordered (env : env) (universe : entry list) (u : unordered) :
    entry list =
  match u with
  | Primary p -> eval_primary env universe p
  | Intersection ops ->
      List.fold_left
        (fun curr op ->
          let res = eval_unordered env curr op in
          intersect_entries curr res)
        universe ops
  | Union ops ->
      List.concat_map (eval_unordered env universe) ops |> dedup_entries
  | Or_else (l, r) ->
      let left = eval_unordered env env.all_entities l in
      if left <> [] then left else eval_unordered env env.all_entities r
  | Exclude (l, r) ->
      let left = eval_unordered env env.all_entities l in
      let right = eval_unordered env left r in
      subtract_entries left right
  | Not op ->
      let excluded = eval_unordered env env.all_entities op in
      subtract_entries universe excluded
  | Has op ->
      let matched = eval_unordered env env.entities_on_characters op in
      let ids =
        List.fold_left
          (fun s e -> IntSet.add (any_id e.state) s)
          IntSet.empty matched
      in
      List.filter
        (fun e ->
          match e.state with
          | St_character ch ->
              List.exists
                (fun (ent : entity_state) -> IntSet.mem ent.id ids)
                ch.entities
          | _ -> false)
        universe
  | At op ->
      let matched = eval_unordered env env.characters op in
      let ids =
        List.fold_left
          (fun s e -> IntSet.add (any_id e.state) s)
          IntSet.empty matched
      in
      List.filter
        (fun e ->
          match (e.state, e.area) with
          | St_character _, _ -> false
          | _, Area_characters { character_id; _ } ->
              IntSet.mem character_id ids
          | _ -> false)
        universe
  | On op ->
      let matched = eval_unordered env env.attachables op in
      let ids =
        List.fold_left
          (fun s e -> IntSet.add (any_id e.state) s)
          IntSet.empty matched
      in
      List.filter
        (fun e ->
          match (e.state, e.area) with
          | ( St_attachment _,
              (Area_hands { card_id; _ } | Area_pile { card_id; _ }) ) ->
              IntSet.mem card_id ids
          | _ -> false)
        universe
  | With op ->
      let matched = eval_unordered env env.attachments op in
      let ids =
        List.fold_left
          (fun s e -> IntSet.add (any_id e.state) s)
          IntSet.empty matched
      in
      List.filter
        (fun e ->
          match e.state with
          | St_entity ent ->
              List.exists
                (fun (att : attachment_state) -> IntSet.mem att.id ids)
                ent.attachments
          | _ -> false)
        universe
  | Recent_opp_from op ->
      let bases = eval_unordered env env.characters op in
      let results = ref [] in
      List.iter
        (fun base_entry ->
          let base_who = area_who base_entry.area in
          let base_chars = (get_player env.game_state base_who).characters in
          let base_idx =
            let rec find i = function
              | [] -> -1
              | (ch : character_state) :: rest ->
                  if ch.id = any_id base_entry.state then i
                  else find (i + 1) rest
            in
            find 0 base_chars
          in
          let opp_who = Player_id.flip base_who in
          let opp_chars =
            (get_player env.game_state opp_who).characters
            |> List.mapi (fun i (ch : character_state) ->
                (IntMap.find ch.id env.entity_map, i))
          in
          let any_alive =
            List.exists
              (fun (e, _) -> get_var_or_zero "alive" e.state <> 0)
              opp_chars
          in
          if opp_chars <> [] && any_alive then
            let first_e, _ = List.hd opp_chars in
            let wrapped = (first_e, List.length opp_chars) :: opp_chars in
            let sorted =
              Nerd_utils.to_sorted_by_scalar wrapped (fun (entry, i) ->
                  if get_var_or_zero "alive" entry.state = 0 then Float.infinity
                  else float_of_int (abs (i - base_idx)))
            in
            results := fst (List.hd sorted) :: !results)
        bases;
      dedup_entries (List.rev !results)

and eval_primary (env : env) (universe : entry list) (p : primary) : entry list
    =
  match p with
  | Area { kind; by_path } -> List.filter (satisfy_area kind by_path) universe
  | Defeated spec ->
      List.filter
        (fun e ->
          match spec with
          | Only -> get_var_opt "alive" e.state = Some 0
          | Ignore -> get_var_opt "alive" e.state <> Some 0)
        universe
  | Definition def_id ->
      List.filter (fun e -> any_def_id e.state = def_id) universe
  | Id id -> (
      match IntMap.find_opt id env.entity_map with
      | Some e -> [ e ]
      | None -> [])
  | Off_stage ->
      List.filter
        (fun e ->
          match e.area with Area_hands _ | Area_pile _ -> true | _ -> false)
        universe
  | On_stage ->
      List.filter
        (fun e ->
          match e.area with Area_hands _ | Area_pile _ -> false | _ -> true)
        universe
  | Position pos -> List.filter (satisfy_position env pos) universe
  | Tag tag ->
      List.filter
        (fun e ->
          List.exists
            (fun t -> String.equal (Tags.entity_tag_to_string t) tag)
            (any_tags e.state))
        universe
  | Type ty -> List.filter (fun e -> any_type e.state = ty) universe
  | Variables (Var_expr bexpr) ->
      List.filter (fun e -> is_truthy (eval_bool_expr env e bexpr)) universe
  | Variables (Var_raw_fn _) -> universe
  | Who w ->
      let target_who =
        match w with My -> env.who | Opp -> Player_id.flip env.who
      in
      List.filter
        (fun e -> Player_id.equal (area_who e.area) target_who)
        universe
  | Tag_of (kind, base) ->
      let matched = eval_unordered env env.characters base in
      let valid_tags =
        match kind with
        | Weapon -> [ "sword"; "claymore"; "pole"; "catalyst"; "bow" ]
        | Element ->
            [ "cryo"; "hydro"; "pyro"; "electro"; "anemo"; "geo"; "dendro" ]
      in
      let collected =
        matched
        |> List.concat_map (fun e ->
            List.map Tags.entity_tag_to_string (any_tags e.state))
        |> List.filter (fun t -> List.mem t valid_tags)
      in
      List.filter
        (fun e ->
          List.exists
            (fun t -> List.mem (Tags.entity_tag_to_string t) collected)
            (any_tags e.state))
        universe

let run_query (state : game_state) (who : Player_id.t) (q : query) :
    any_state list =
  let env = build_env state who in
  let entries =
    match q with
    | Unordered u ->
        eval_unordered env env.all_entities u
        |> dedup_entries
        |> List.sort (fun a b -> Int.compare a.index b.index)
    | Order_by { base; specs; limit } ->
        let raw = eval_unordered env env.all_entities base |> dedup_entries in
        let sorted =
          Nerd_utils.to_sorted_by raw (fun e ->
              let keys =
                List.map
                  (function
                    | Order_expr ne -> eval_num_expr env e ne
                    | Order_raw_fn _ -> 0.)
                  specs
              in
              keys @ [ float_of_int e.index ])
        in
        let limited =
          match limit with
          | None -> sorted
          | Some n -> CCList.take (max 0 n) sorted
        in
        limited
  in
  List.map (fun e -> e.state) entries

let run_sexpr_query (state : game_state) (who : Player_id.t) (expr : S_expr.t) :
    any_state list =
  run_query state who (Query_ast.of_sexpr expr)
