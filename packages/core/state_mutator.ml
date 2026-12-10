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
module Proto = Nerd_typings.Proto
open Core_types

type state_update = {
  state : game_state;
  can_resume : bool;
  state_mutations : mutation list;
}

type state_notification = {
  update : state_update;
  exposed_mutations : Proto.Mutation.ExposedMutation.t list;
}

type callbacks = {
  logger : Log.t option;
  on_notify : state_notification -> unit;
  on_pause : state_update -> unit;
}

type t = {
  mutable state : game_state;
  mutable area_cache : entity_area IntMap.t;
  mutable pending_notification_mutations : mutation list;
  mutable pending_pause_mutations : mutation list;
  callbacks : callbacks;
}

let create initial_state callbacks : t =
  {
    state = initial_state;
    area_cache = IntMap.empty;
    pending_notification_mutations = [];
    pending_pause_mutations = [];
    callbacks;
  }

let log m ty value =
  match m.callbacks.logger with Some l -> Log.log l ty value | None -> ()

let with_sub_log m ty value f =
  match m.callbacks.logger with
  | Some l -> Log.with_sub_log l ty value f
  | None -> f ()

let rec invalidate_area_cache m st =
  m.area_cache <- IntMap.remove (any_id st) m.area_cache;
  match st with
  | St_character ch ->
      List.iter (fun e -> invalidate_area_cache m (St_entity e)) ch.entities
  | St_entity ent ->
      List.iter
        (fun a -> invalidate_area_cache m (St_attachment a))
        ent.attachments
  | St_attachment _ -> ()

let get_entity_area m id =
  match IntMap.find_opt id m.area_cache with
  | Some area -> area
  | None ->
      let area = Core_utils.get_entity_area m.state id in
      m.area_cache <- IntMap.add id area m.area_cache;
      area

let mutate m mut =
  m.state <- Mutation.apply_mutation m.state mut;
  (match Mutation.stringify_mutation mut with
  | Some s -> log m Log.Mutation s
  | None -> ());
  m.pending_notification_mutations <- m.pending_notification_mutations @ [ mut ];
  m.pending_pause_mutations <- m.pending_pause_mutations @ [ mut ];
  (match mut with
  | Move_entity mv -> invalidate_area_cache m (St_entity mv.value)
  | Remove_entity rm -> invalidate_area_cache m rm.old_state
  | _ -> ());
  mut

let reset_state m state mutations =
  m.state <- state;
  m.area_cache <- IntMap.empty;
  m.pending_notification_mutations <-
    m.pending_notification_mutations @ mutations;
  m.pending_pause_mutations <- m.pending_pause_mutations @ mutations

let notify ?(force = false) ?(can_resume = false) ?(exposed_mutations = []) m =
  let state_mutations = m.pending_notification_mutations in
  m.pending_notification_mutations <- [];
  if force || state_mutations <> [] || exposed_mutations <> [] then
    m.callbacks.on_notify
      {
        update = { state = m.state; can_resume; state_mutations };
        exposed_mutations;
      }

let notify_and_pause ?(force = false) ?(can_resume = false)
    ?(exposed_mutations = []) m =
  notify ~force ~can_resume ~exposed_mutations m;
  let state_mutations = m.pending_pause_mutations in
  m.pending_pause_mutations <- [];
  m.callbacks.on_pause { state = m.state; can_resume; state_mutations }

let step_random m =
  match mutate m (Step_random { out_value = 0 }) with
  | Step_random r -> r.out_value
  | _ -> assert false

let step_id m =
  match mutate m (Step_id { out_value = 0 }) with
  | Step_id r -> r.out_value
  | _ -> assert false

let random_int m bound =
  if bound <= 0 then invalid_arg "random_int: non-positive bound"
  else step_random m mod bound

let random_choice m = function
  | [] -> raise (Error.Core_internal_error "random_choice on empty list")
  | xs -> List.nth xs (random_int m (List.length xs))

let shuffle_tail m lst count =
  let arr = Array.of_list lst in
  let len = Array.length arr in
  let stop = max 0 (len - count) in
  for i = len - 1 downto stop do
    if i >= 0 then (
      let j = step_random m mod (i + 1) in
      let tmp = arr.(i) in
      arr.(i) <- arr.(j);
      arr.(j) <- tmp)
  done;
  Array.to_list arr

let shuffle m lst = shuffle_tail m lst (List.length lst)

let random_subset m lst count =
  if count <= 0 then []
  else
    let len = List.length lst in
    let k = min count len in
    let shuffled = shuffle_tail m lst k in
    CCList.drop (len - k) shuffled

let random_dice m count always_omni =
  List.init count (fun _ ->
      if always_omni then Dice_type.Omni
      else Dice_type.of_int_exn ((step_random m mod 8) + 1))

let fork_for_skill m ~on_notify =
  create m.state
    {
      logger = m.callbacks.logger;
      on_notify;
      on_pause =
        (fun _ ->
          raise (Error.Data_error "Async operation is not permitted in skill"));
    }

let with_batch m ~leading_exposed f =
  notify m;
  let state_muts = ref [] in
  let exposed_muts = ref [] in
  let draft =
    fork_for_skill m ~on_notify:(fun notif ->
        state_muts := !state_muts @ notif.update.state_mutations;
        exposed_muts := !exposed_muts @ notif.exposed_mutations)
  in
  let res = f draft in
  notify draft;
  reset_state m draft.state !state_muts;
  notify m ~exposed_mutations:(leading_exposed res @ !exposed_muts);
  res
