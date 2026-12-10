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

open Js_of_ocaml
open Nerd_typings.Common_enums
module Proto = Nerd_typings.Proto
open Nerd_core

type session = {
  mutable step : Game.Step_runner.step;
  state_ref : Core_types.game_state ref;
}

let sessions : (int, session) Hashtbl.t = Hashtbl.create 16
let next_handle = ref 1

let uint8_array_of_string (s : string) : Typed_array.uint8Array Js.t =
  let len = String.length s in
  let arr = new%js Typed_array.uint8Array len in
  for i = 0 to len - 1 do
    Typed_array.set arr i (Char.code s.[i])
  done;
  arr

let string_of_uint8_array (arr : Typed_array.uint8Array Js.t) : string =
  let len = arr##.length in
  String.init len (fun i -> Char.chr (Typed_array.unsafe_get arr i))

let encode_step_result (step : Game.Step_runner.step) =
  match step with
  | Game.Step_runner.Needs_rpc { who; request; _ } ->
      let bytes =
        Ocaml_protoc_plugin.Writer.contents (Proto.Rpc.Request.to_proto request)
      in
      Js.Unsafe.obj
        [|
          ("done", Js.Unsafe.inject Js._false);
          ("who", Js.Unsafe.inject (Player_id.to_int who));
          ("winner", Js.Unsafe.inject (-1));
          ("requestBytes", Js.Unsafe.inject (uint8_array_of_string bytes));
        |]
  | Game.Step_runner.Finished { winner; _ } ->
      let winner_int =
        match winner with None -> -1 | Some w -> Player_id.to_int w
      in
      Js.Unsafe.obj
        [|
          ("done", Js.Unsafe.inject Js._true);
          ("who", Js.Unsafe.inject (-1));
          ("winner", Js.Unsafe.inject winner_int);
          ("requestBytes", Js.Unsafe.inject (new%js Typed_array.uint8Array 0));
        |]

let get_session handle =
  match Hashtbl.find_opt sessions handle with
  | Some s -> s
  | None -> failwith (Printf.sprintf "Unknown game handle %d" handle)

let create_sample_game (seed : int) =
  let cfg = { (Core_types.default_game_config ()) with random_seed = seed } in
  let init_state =
    Game.create_initial_state ~config:cfg ~data:Sample_cards.sample_data
      (Sample_cards.sample_deck_p0, Sample_cards.sample_deck_p1)
  in
  let state_ref = ref init_state in
  let step =
    Game.Step_runner.start ~on_pause:(fun st _ _ -> state_ref := st) init_state
  in
  let handle = !next_handle in
  incr next_handle;
  Hashtbl.add sessions handle { step; state_ref };
  let initial_result = encode_step_result step in
  Js.Unsafe.obj
    [|
      ("handle", Js.Unsafe.inject handle);
      ("step", Js.Unsafe.inject initial_result);
    |]

let step_game_proto (handle : int) (resp_bytes : Typed_array.uint8Array Js.t) =
  let sess = get_session handle in
  match sess.step with
  | Game.Step_runner.Finished _ as fin -> encode_step_result fin
  | Game.Step_runner.Needs_rpc { resume; _ } -> (
      let raw = string_of_uint8_array resp_bytes in
      let reader = Ocaml_protoc_plugin.Reader.create raw in
      match Proto.Rpc.Response.from_proto reader with
      | Error _ -> failwith "Invalid protobuf Response bytes"
      | Ok resp ->
          let next = resume resp in
          sess.step <- next;
          (match next with
          | Game.Step_runner.Finished { state; _ } -> sess.state_ref := state
          | Game.Step_runner.Needs_rpc _ -> ());
          encode_step_result next)

let get_game_state_proto (handle : int) (viewer : int) :
    Typed_array.uint8Array Js.t =
  let sess = get_session handle in
  let who = Player_id.of_int_exn viewer in
  let exposed = Io.expose_state who !(sess.state_ref) in
  let bytes =
    Ocaml_protoc_plugin.Writer.contents (Proto.State.State.to_proto exposed)
  in
  uint8_array_of_string bytes

let summary_json_of_state (st : Core_types.game_state) : string =
  let p0, p1 = st.players in
  let char_json (ch : Core_types.character_state) =
    `Assoc
      [
        ("id", `Int ch.id);
        ("defId", `Int ch.definition.id);
        ("hp", `Int (Core_types.get_var_or_zero "health" (St_character ch)));
        ("energy", `Int (Core_types.get_var_or_zero "energy" (St_character ch)));
        ( "alive",
          `Bool (Core_types.get_var_or_zero "alive" (St_character ch) = 1) );
      ]
  in
  let player_json (p : Core_types.player_state) =
    `Assoc
      [
        ("who", `Int (Player_id.to_int p.who));
        ("activeId", `Int p.active_character_id);
        ("diceCount", `Int (List.length p.dice));
        ("handCount", `Int (List.length p.hands));
        ("characters", `List (List.map char_json p.characters));
      ]
  in
  let winner_json =
    match st.winner with None -> `Null | Some w -> `Int (Player_id.to_int w)
  in
  Yojson.Safe.to_string
    (`Assoc
       [
         ("round", `Int st.round_number);
         ("phase", `String (Core_types.phase_type_to_string st.phase));
         ("currentTurn", `Int (Player_id.to_int st.current_turn));
         ("winner", winner_json);
         ("players", `List [ player_json p0; player_json p1 ]);
       ])

let get_game_summary_json (handle : int) : Js.js_string Js.t =
  let sess = get_session handle in
  Js.string (summary_json_of_state !(sess.state_ref))

let destroy_game (handle : int) : unit = Hashtbl.remove sessions handle

let () =
  Js.export "nerdInvokation"
    object%js
      method createSampleGame seed = create_sample_game seed
      method stepGameProto handle resp = step_game_proto handle resp

      method getGameStateProto handle viewer =
        get_game_state_proto handle viewer

      method getGameSummaryJson handle = get_game_summary_json handle
      method destroyGame handle = destroy_game handle
    end
