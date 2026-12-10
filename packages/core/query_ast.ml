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

type who_spec = My | Opp [@@deriving show, eq]

type area_kind =
  | Area_characters
  | Area_combat_statuses
  | Area_summons
  | Area_supports
  | Area_hands
  | Area_pile
[@@deriving show, eq]

type position_spec = Active | Standby | Prev | Next [@@deriving show, eq]
type defeated_spec = Only | Ignore [@@deriving show, eq]
type tag_of_kind = Element | Weapon [@@deriving show, eq]
type cmp_op = Gt | Ge | Eq | Le | Lt | Ne [@@deriving show, eq]

type num_expr =
  | Var of string
  | Const of float
  | Special_dice_cost
  | Special_in_initial_pile
  | Add of num_expr list
  | Mul of num_expr list
  | Neg of num_expr
  | Sub of num_expr * num_expr
  | Recip of num_expr
  | Div of num_expr * num_expr
  | Mod of num_expr * num_expr
  | Min of num_expr list
  | Max of num_expr list
[@@deriving show, eq]

type bool_expr =
  | Not_b of bool_expr
  | And_b of bool_expr list
  | Or_b of bool_expr list
  | Cmp of cmp_op * num_expr * num_expr
[@@deriving show, eq]

type var_spec = Var_expr of bool_expr | Var_raw_fn of string
type order_spec = Order_expr of num_expr | Order_raw_fn of string

type primary =
  | Who of who_spec
  | Type of Tags.any_entity_type
  | Area of { kind : area_kind; by_path : bool }
  | On_stage
  | Off_stage
  | Position of position_spec
  | Defeated of defeated_spec
  | Variables of var_spec
  | Id of int
  | Definition of int
  | Tag of string
  | Tag_of of tag_of_kind * unordered

and unordered =
  | Primary of primary
  | Intersection of unordered list
  | Union of unordered list
  | Or_else of unordered * unordered
  | Exclude of unordered * unordered
  | Not of unordered
  | Has of unordered
  | At of unordered
  | With of unordered
  | On of unordered
  | Recent_opp_from of unordered

type query =
  | Unordered of unordered
  | Order_by of {
      base : unordered;
      specs : order_spec list;
      limit : int option;
    }

let who_to_string = function My -> "my" | Opp -> "opp"
let who_of_string = function "my" -> Some My | "opp" -> Some Opp | _ -> None

let area_kind_to_string = function
  | Area_characters -> "characters"
  | Area_combat_statuses -> "combatStatuses"
  | Area_summons -> "summons"
  | Area_supports -> "supports"
  | Area_hands -> "hands"
  | Area_pile -> "pile"

let area_kind_of_string = function
  | "characters" -> Some Area_characters
  | "combatStatuses" -> Some Area_combat_statuses
  | "summons" -> Some Area_summons
  | "supports" -> Some Area_supports
  | "hands" -> Some Area_hands
  | "pile" -> Some Area_pile
  | _ -> None

let position_to_string = function
  | Active -> "active"
  | Standby -> "standby"
  | Prev -> "prev"
  | Next -> "next"

let position_of_string = function
  | "active" -> Some Active
  | "standby" -> Some Standby
  | "prev" -> Some Prev
  | "next" -> Some Next
  | _ -> None

let defeated_to_string = function Only -> "only" | Ignore -> "ignore"

let defeated_of_string = function
  | "only" -> Some Only
  | "ignore" -> Some Ignore
  | _ -> None

let cmp_op_to_string = function
  | Gt -> ">"
  | Ge -> ">="
  | Eq -> "="
  | Le -> "<="
  | Lt -> "<"
  | Ne -> "!="

let cmp_op_of_string = function
  | ">" -> Some Gt
  | ">=" -> Some Ge
  | "=" -> Some Eq
  | "<=" -> Some Le
  | "<" -> Some Lt
  | "!=" -> Some Ne
  | _ -> None

let rec num_expr_to_sexpr : num_expr -> S_expr.t = function
  | Var s -> Str s
  | Const f -> Num f
  | Special_dice_cost -> List [ Str "special:diceCost" ]
  | Special_in_initial_pile -> List [ Str "special:inInitialPile" ]
  | Add xs -> List (Str "+" :: List.map num_expr_to_sexpr xs)
  | Mul xs -> List (Str "*" :: List.map num_expr_to_sexpr xs)
  | Neg x -> List [ Str "-"; num_expr_to_sexpr x ]
  | Sub (a, b) -> List [ Str "-"; num_expr_to_sexpr a; num_expr_to_sexpr b ]
  | Recip x -> List [ Str "/"; num_expr_to_sexpr x ]
  | Div (a, b) -> List [ Str "/"; num_expr_to_sexpr a; num_expr_to_sexpr b ]
  | Mod (a, b) -> List [ Str "%"; num_expr_to_sexpr a; num_expr_to_sexpr b ]
  | Min xs -> List (Str "min" :: List.map num_expr_to_sexpr xs)
  | Max xs -> List (Str "max" :: List.map num_expr_to_sexpr xs)

let rec bool_expr_to_sexpr : bool_expr -> S_expr.t = function
  | Not_b b -> List [ Str "not"; bool_expr_to_sexpr b ]
  | And_b bs -> List (Str "and" :: List.map bool_expr_to_sexpr bs)
  | Or_b bs -> List (Str "or" :: List.map bool_expr_to_sexpr bs)
  | Cmp (op, a, b) ->
      List
        [ Str (cmp_op_to_string op); num_expr_to_sexpr a; num_expr_to_sexpr b ]

let var_spec_to_sexpr : var_spec -> S_expr.t = function
  | Var_expr b -> List [ Str "expr"; bool_expr_to_sexpr b ]
  | Var_raw_fn s -> List [ Str "fn"; Str s ]

let order_spec_to_sexpr : order_spec -> S_expr.t = function
  | Order_expr e -> List [ Str "expr"; num_expr_to_sexpr e ]
  | Order_raw_fn s -> List [ Str "fn"; Str s ]

let rec primary_to_sexpr : primary -> S_expr.t = function
  | Who w -> List [ Str "who"; Str (who_to_string w) ]
  | Type t -> List [ Str "type"; Str (Tags.any_entity_type_to_string t) ]
  | Area { kind; by_path } ->
      List
        [
          Str "area";
          Str (area_kind_to_string kind);
          Str (if by_path then "true" else "false");
        ]
  | On_stage -> List [ Str "onStage" ]
  | Off_stage -> List [ Str "offStage" ]
  | Position p -> List [ Str "position"; Str (position_to_string p) ]
  | Defeated d -> List [ Str "defeated"; Str (defeated_to_string d) ]
  | Variables spec -> List [ Str "variables"; var_spec_to_sexpr spec ]
  | Id n -> List [ Str "id"; Num (float_of_int n) ]
  | Definition n -> List [ Str "definition"; Num (float_of_int n) ]
  | Tag s -> List [ Str "tag"; Str s ]
  | Tag_of (k, base) ->
      let ks = match k with Element -> "element" | Weapon -> "weapon" in
      List [ Str "tagOf"; Str ks; unordered_to_sexpr base ]

and unordered_to_sexpr : unordered -> S_expr.t = function
  | Primary p -> primary_to_sexpr p
  | Intersection xs ->
      List (Str "intersection" :: List.map unordered_to_sexpr xs)
  | Union xs -> List (Str "union" :: List.map unordered_to_sexpr xs)
  | Or_else (l, r) ->
      List [ Str "orElse"; unordered_to_sexpr l; unordered_to_sexpr r ]
  | Exclude (l, r) ->
      List [ Str "exclude"; unordered_to_sexpr l; unordered_to_sexpr r ]
  | Not x -> List [ Str "not"; unordered_to_sexpr x ]
  | Has x -> List [ Str "has"; unordered_to_sexpr x ]
  | At x -> List [ Str "at"; unordered_to_sexpr x ]
  | With x -> List [ Str "with"; unordered_to_sexpr x ]
  | On x -> List [ Str "on"; unordered_to_sexpr x ]
  | Recent_opp_from x -> List [ Str "recentOppFrom"; unordered_to_sexpr x ]

let to_sexpr : query -> S_expr.t = function
  | Unordered u -> unordered_to_sexpr u
  | Order_by { base; specs; limit } ->
      let lim =
        match limit with None -> Float.infinity | Some n -> float_of_int n
      in
      List
        [
          Str "orderBy";
          unordered_to_sexpr base;
          List (List.map order_spec_to_sexpr specs);
          Num lim;
        ]

let rec num_expr_of_sexpr : S_expr.t -> num_expr = function
  | Str s -> Var s
  | Num f -> Const f
  | List [ Str "special:diceCost" ] -> Special_dice_cost
  | List [ Str "special:inInitialPile" ] -> Special_in_initial_pile
  | List (Str "+" :: xs) -> Add (List.map num_expr_of_sexpr xs)
  | List (Str "*" :: xs) -> Mul (List.map num_expr_of_sexpr xs)
  | List [ Str "-"; x ] -> Neg (num_expr_of_sexpr x)
  | List [ Str "-"; a; b ] -> Sub (num_expr_of_sexpr a, num_expr_of_sexpr b)
  | List [ Str "/"; x ] -> Recip (num_expr_of_sexpr x)
  | List [ Str "/"; a; b ] -> Div (num_expr_of_sexpr a, num_expr_of_sexpr b)
  | List [ Str "%"; a; b ] -> Mod (num_expr_of_sexpr a, num_expr_of_sexpr b)
  | List (Str "min" :: xs) -> Min (List.map num_expr_of_sexpr xs)
  | List (Str "max" :: xs) -> Max (List.map num_expr_of_sexpr xs)
  | e -> failwith ("Invalid num_expr: " ^ S_expr.stringify e)

let rec bool_expr_of_sexpr : S_expr.t -> bool_expr = function
  | List [ Str "not"; b ] -> Not_b (bool_expr_of_sexpr b)
  | List (Str "and" :: bs) -> And_b (List.map bool_expr_of_sexpr bs)
  | List (Str "or" :: bs) -> Or_b (List.map bool_expr_of_sexpr bs)
  | List [ Str op; a; b ] -> (
      match cmp_op_of_string op with
      | Some cmp -> Cmp (cmp, num_expr_of_sexpr a, num_expr_of_sexpr b)
      | None -> failwith ("Unknown bool_expr op: " ^ op))
  | e -> failwith ("Invalid bool_expr: " ^ S_expr.stringify e)

let var_spec_of_sexpr : S_expr.t -> var_spec = function
  | List [ Str "expr"; b ] -> Var_expr (bool_expr_of_sexpr b)
  | List [ Str "fn"; Str s ] -> Var_raw_fn s
  | e -> failwith ("Invalid var_spec: " ^ S_expr.stringify e)

let order_spec_of_sexpr : S_expr.t -> order_spec = function
  | List [ Str "expr"; e ] -> Order_expr (num_expr_of_sexpr e)
  | List [ Str "fn"; Str s ] -> Order_raw_fn s
  | e -> failwith ("Invalid order_spec: " ^ S_expr.stringify e)

let rec unordered_of_sexpr : S_expr.t -> unordered = function
  | List [ Str "who"; Str w ] -> (
      match who_of_string w with
      | Some who -> Primary (Who who)
      | None -> failwith ("Invalid who: " ^ w))
  | List [ Str "type"; Str t ] -> (
      match Tags.any_entity_type_of_string t with
      | Some ty -> Primary (Type ty)
      | None -> failwith ("Invalid entity type: " ^ t))
  | List [ Str "area"; Str a; Str b ] -> (
      match (area_kind_of_string a, b) with
      | Some kind, "true" -> Primary (Area { kind; by_path = true })
      | Some kind, "false" -> Primary (Area { kind; by_path = false })
      | _ -> failwith ("Invalid area: " ^ a ^ " " ^ b))
  | List [ Str "onStage" ] -> Primary On_stage
  | List [ Str "offStage" ] -> Primary Off_stage
  | List [ Str "position"; Str p ] -> (
      match position_of_string p with
      | Some pos -> Primary (Position pos)
      | None -> failwith ("Invalid position: " ^ p))
  | List [ Str "defeated"; Str d ] -> (
      match defeated_of_string d with
      | Some def -> Primary (Defeated def)
      | None -> failwith ("Invalid defeated: " ^ d))
  | List [ Str "variables"; spec ] ->
      Primary (Variables (var_spec_of_sexpr spec))
  | List [ Str "id"; Num n ] -> Primary (Id (int_of_float n))
  | List [ Str "definition"; Num n ] -> Primary (Definition (int_of_float n))
  | List [ Str "tag"; Str t ] -> Primary (Tag t)
  | List [ Str "tagOf"; Str k; base ] ->
      let kind =
        match k with
        | "element" -> Element
        | "weapon" -> Weapon
        | _ -> failwith ("Invalid tagOf kind: " ^ k)
      in
      Primary (Tag_of (kind, unordered_of_sexpr base))
  | List (Str "intersection" :: xs) ->
      Intersection (List.map unordered_of_sexpr xs)
  | List (Str "union" :: xs) -> Union (List.map unordered_of_sexpr xs)
  | List [ Str "orElse"; l; r ] ->
      Or_else (unordered_of_sexpr l, unordered_of_sexpr r)
  | List [ Str "exclude"; l; r ] ->
      Exclude (unordered_of_sexpr l, unordered_of_sexpr r)
  | List [ Str "not"; x ] -> Not (unordered_of_sexpr x)
  | List [ Str "has"; x ] -> Has (unordered_of_sexpr x)
  | List [ Str "at"; x ] -> At (unordered_of_sexpr x)
  | List [ Str "with"; x ] -> With (unordered_of_sexpr x)
  | List [ Str "on"; x ] -> On (unordered_of_sexpr x)
  | List [ Str "recentOppFrom"; x ] -> Recent_opp_from (unordered_of_sexpr x)
  | e -> failwith ("Invalid unordered query: " ^ S_expr.stringify e)

let of_sexpr : S_expr.t -> query = function
  | List [ Str "orderBy"; base; List specs; Num lim ] ->
      let limit =
        if Float.is_infinite lim then None else Some (int_of_float lim)
      in
      Order_by
        {
          base = unordered_of_sexpr base;
          specs = List.map order_spec_of_sexpr specs;
          limit;
        }
  | e -> Unordered (unordered_of_sexpr e)

(** Fluent / composable OCaml DSL mirroring `$` in TypeScript. *)
module Dsl = struct
  type defeated_mode = No_defeated | Only_defeated | Include_defeated

  type builder = {
    defeated : defeated_mode;
    constraints : unordered list;
    wrap : (unordered -> unordered) option;
  }

  let empty_builder = { defeated = No_defeated; constraints = []; wrap = None }
  let add_constraint u b = { b with constraints = b.constraints @ [ u ] }
  let add_primary p b = add_constraint (Primary p) b

  let to_unordered (b : builder) : unordered =
    let def_constraints =
      match b.defeated with
      | No_defeated -> [ Primary (Defeated Ignore) ]
      | Only_defeated -> [ Primary (Defeated Only) ]
      | Include_defeated -> []
    in
    let all = def_constraints @ b.constraints in
    let flat =
      List.concat_map (function Intersection xs -> xs | x -> [ x ]) all
    in
    let deduped =
      List.fold_left
        (fun acc x ->
          if List.exists (fun y -> y = x) acc then acc else acc @ [ x ])
        [] flat
    in
    let base =
      match deduped with [ single ] -> single | many -> Intersection many
    in
    match b.wrap with None -> base | Some f -> f base

  let q (b : builder) : query = Unordered (to_unordered b)
  let my b = add_primary (Who My) b
  let opp b = add_primary (Who Opp) b

  let character b =
    add_primary (Area { kind = Area_characters; by_path = true }) b

  let v_character b =
    add_primary (Area { kind = Area_characters; by_path = false }) b

  let hand b = add_primary (Area { kind = Area_hands; by_path = true }) b
  let v_hand b = add_primary (Area { kind = Area_hands; by_path = false }) b
  let pile b = add_primary (Area { kind = Area_pile; by_path = true }) b
  let v_pile b = add_primary (Area { kind = Area_pile; by_path = false }) b

  let combat_status b =
    add_primary (Area { kind = Area_combat_statuses; by_path = true }) b

  let summon b = add_primary (Area { kind = Area_summons; by_path = true }) b
  let support b = add_primary (Area { kind = Area_supports; by_path = true }) b
  let attachment b = add_primary (Type Attachment) b
  let status b = add_primary (Type (Entity Status)) b
  let equipment b = add_primary (Type (Entity Equipment)) b
  let event_card b = add_primary (Type (Entity Event_card)) b

  let equipped b =
    b |> add_primary On_stage |> add_primary (Type (Entity Equipment))

  let on_stage b = add_primary On_stage b
  let off_stage b = add_primary Off_stage b
  let active b = b |> character |> add_primary (Position Active)
  let standby b = b |> character |> add_primary (Position Standby)
  let prev b = b |> character |> add_primary (Position Prev)
  let next b = b |> character |> add_primary (Position Next)
  let only_defeated b = { b with defeated = Only_defeated }
  let includes_defeated b = { b with defeated = Include_defeated }
  let id n b = add_primary (Id n) b
  let def n b = add_primary (Definition n) b
  let tag t b = add_primary (Tag (Tags.entity_tag_to_string t)) b
  let tag_str s b = add_primary (Tag s) b
  let element_of inner b = add_primary (Tag_of (Element, to_unordered inner)) b
  let weapon_of inner b = add_primary (Tag_of (Weapon, to_unordered inner)) b
  let var_expr expr b = add_primary (Variables (Var_expr expr)) b

  let var_cmp name op v b =
    var_expr (Cmp (op, Var name, Const (float_of_int v))) b

  let var_eq name v b = var_cmp name Eq v b
  let var_gt name v b = var_cmp name Gt v b
  let var_ge name v b = var_cmp name Ge v b
  let var_lt name v b = var_cmp name Lt v b
  let var_le name v b = var_cmp name Le v b
  let var_ne name v b = var_cmp name Ne v b
  let var_cmp_vars lhs op rhs b = var_expr (Cmp (op, Var lhs, Var rhs)) b

  let cost op v b =
    var_expr (Cmp (op, Special_dice_cost, Const (float_of_int v))) b

  let not_initial b = var_expr (Cmp (Eq, Special_in_initial_pile, Const 0.)) b
  let has_q inner b = add_constraint (Has (to_unordered inner)) b
  let at_q inner b = add_constraint (At (to_unordered inner)) b
  let with_q inner b = add_constraint (With (to_unordered inner)) b
  let on_q inner b = add_constraint (On (to_unordered inner)) b
  let not_q inner b = add_constraint (Not (to_unordered inner)) b

  let recent_opp_from_q inner b =
    add_constraint (Recent_opp_from (to_unordered inner)) b

  let wrap_u u : builder =
    { defeated = Include_defeated; constraints = [ u ]; wrap = None }

  let exclude rhs lhs = wrap_u (Exclude (to_unordered lhs, to_unordered rhs))
  let or_else rhs lhs = wrap_u (Or_else (to_unordered lhs, to_unordered rhs))
  let union xs = wrap_u (Union (List.map to_unordered xs))
  let inter xs = wrap_u (Intersection (List.map to_unordered xs))
  let with_ (b : builder) : builder = wrap_u (With (to_unordered b))
  let has (b : builder) : builder = wrap_u (Has (to_unordered b))
  let at (b : builder) : builder = wrap_u (At (to_unordered b))
  let on (b : builder) : builder = wrap_u (On (to_unordered b))
  let not_ (b : builder) : builder = wrap_u (Not (to_unordered b))

  let recent_opp_from (b : builder) : builder =
    wrap_u (Recent_opp_from (to_unordered b))

  let order_by ?limit specs base =
    Order_by { base = to_unordered base; specs; limit }

  let order_by_u ?limit specs base = Order_by { base; specs; limit }

  module Macros = struct
    let my_active = q (empty_builder |> my |> active)
    let opp_active = q (empty_builder |> opp |> active)

    let my_first_energy_not_full =
      empty_builder |> my |> character
      |> var_cmp_vars "energy" Lt "maxEnergy"
      |> order_by ~limit:1 []

    let opp_active_prioritized =
      empty_builder |> opp |> character |> var_gt "health" 0
      |> order_by ~limit:1 []

    let my_min_health =
      empty_builder |> my |> character
      |> order_by ~limit:1 [ Order_expr (Var "health") ]

    let opp_min_health =
      empty_builder |> opp |> character
      |> order_by ~limit:1 [ Order_expr (Var "health") ]

    let my_max_health =
      empty_builder |> my |> character
      |> order_by ~limit:1 [ Order_expr (Sub (Const 0., Var "health")) ]

    let opp_max_health =
      empty_builder |> opp |> character
      |> order_by ~limit:1 [ Order_expr (Sub (Const 0., Var "health")) ]

    let my_most_injured =
      empty_builder |> my |> character
      |> order_by ~limit:1 [ Order_expr (Sub (Var "health", Var "maxHealth")) ]

    let opp_most_injured =
      empty_builder |> opp |> character
      |> order_by ~limit:1 [ Order_expr (Sub (Var "health", Var "maxHealth")) ]

    let my_least_injured =
      empty_builder |> my |> character
      |> order_by ~limit:1 [ Order_expr (Sub (Var "maxHealth", Var "health")) ]

    let opp_least_injured =
      empty_builder |> opp |> character
      |> order_by ~limit:1 [ Order_expr (Sub (Var "maxHealth", Var "health")) ]

    let my_hands_order_by_cost =
      empty_builder |> my |> hand
      |> order_by [ Order_expr (Sub (Const 0., Special_dice_cost)) ]

    let opp_hands_order_by_cost =
      empty_builder |> opp |> hand
      |> order_by [ Order_expr (Sub (Const 0., Special_dice_cost)) ]

    let my_hands_not_free = q (empty_builder |> my |> hand |> cost Gt 0)
    let opp_hands_not_free = q (empty_builder |> opp |> hand |> cost Gt 0)
    let my_pile_not_free = q (empty_builder |> my |> pile |> cost Gt 0)
    let opp_pile_not_free = q (empty_builder |> opp |> pile |> cost Gt 0)
  end
end
