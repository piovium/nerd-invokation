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

let extension_id_offset = 50_000_000

type character_entry = {
  id : int;
  version : Version.version_info;
  tags : Tags.character_tag list;
  var_configs : Tags.variable_config StrMap.t;
  skill_ids : int list;
  associated_nightsouls_blessing_id : int option;
  enabled_lunar_reactions : Lunar_reaction.t list;
  special_energy : special_energy_config option;
}

type passive_skill_entry = {
  id : int;
  version : Version.version_info;
  var_configs : Tags.variable_config StrMap.t;
  skills : skill_definition list;
}

type initiative_skill_entry = {
  id : int;
  version : Version.version_info;
  skill : skill_definition;
}

type data_store = {
  characters : character_entry list IntMap.t;
  entities : entity_definition list IntMap.t;
  attachments : attachment_definition list IntMap.t;
  extensions : extension_definition list IntMap.t;
  initiative_skills : initiative_skill_entry list IntMap.t;
  passive_skills : passive_skill_entry list IntMap.t;
}

let empty_store : data_store =
  {
    characters = IntMap.empty;
    entities = IntMap.empty;
    attachments = IntMap.empty;
    extensions = IntMap.empty;
    initiative_skills = IntMap.empty;
    passive_skills = IntMap.empty;
  }

let add_entry id v map =
  IntMap.update id
    (function None -> Some [ v ] | Some xs -> Some (xs @ [ v ]))
    map

let register_character (e : character_entry) (s : data_store) : data_store =
  { s with characters = add_entry e.id e s.characters }

let register_entity (e : entity_definition) (s : data_store) : data_store =
  { s with entities = add_entry e.id e s.entities }

let register_attachment (a : attachment_definition) (s : data_store) :
    data_store =
  { s with attachments = add_entry a.id a s.attachments }

let register_extension (e : extension_definition) (s : data_store) : data_store
    =
  { s with extensions = add_entry e.id e s.extensions }

let register_initiative_skill (sk : initiative_skill_entry) (s : data_store) :
    data_store =
  { s with initiative_skills = add_entry sk.id sk s.initiative_skills }

let register_passive_skill (sk : passive_skill_entry) (s : data_store) :
    data_store =
  { s with passive_skills = add_entry sk.id sk s.passive_skills }

type version_resolver = {
  resolve_character : character_entry list -> character_entry option;
  resolve_entity : entity_definition list -> entity_definition option;
  resolve_attachment :
    attachment_definition list -> attachment_definition option;
  resolve_extension : extension_definition list -> extension_definition option;
  resolve_initiative :
    initiative_skill_entry list -> initiative_skill_entry option;
  resolve_passive : passive_skill_entry list -> passive_skill_entry option;
}

let official_resolver (vmap : Version.official_version_map) : version_resolver =
  {
    resolve_character =
      Version.resolve_with_map vmap
        (fun (c : character_entry) -> c.id)
        (fun (c : character_entry) -> c.version);
    resolve_entity =
      Version.resolve_with_map vmap
        (fun (e : entity_definition) -> e.id)
        (fun (e : entity_definition) -> e.version);
    resolve_attachment =
      Version.resolve_with_map vmap
        (fun (a : attachment_definition) -> a.id)
        (fun (a : attachment_definition) -> a.version);
    resolve_extension =
      Version.resolve_with_map vmap
        (fun (e : extension_definition) -> e.id)
        (fun (e : extension_definition) -> e.version);
    resolve_initiative =
      Version.resolve_with_map vmap
        (fun (s : initiative_skill_entry) -> s.id)
        (fun (s : initiative_skill_entry) -> s.version);
    resolve_passive =
      Version.resolve_with_map vmap
        (fun (s : passive_skill_entry) -> s.id)
        (fun (s : passive_skill_entry) -> s.version);
  }

let resolve_map resolve_fns map =
  IntMap.fold
    (fun id defs acc ->
      let found = List.find_map (fun fn -> fn defs) resolve_fns in
      match found with Some d -> IntMap.add id d acc | None -> acc)
    map IntMap.empty

let resolve (resolvers : version_resolver list) (store : data_store) : game_data
    =
  let extensions =
    resolve_map
      (List.map (fun r -> r.resolve_extension) resolvers)
      store.extensions
  in
  let initiative_skills =
    resolve_map
      (List.map (fun r -> r.resolve_initiative) resolvers)
      store.initiative_skills
  in
  let passive_skills =
    resolve_map
      (List.map (fun r -> r.resolve_passive) resolvers)
      store.passive_skills
  in
  let entities =
    resolve_map (List.map (fun r -> r.resolve_entity) resolvers) store.entities
  in
  let attachments =
    resolve_map
      (List.map (fun r -> r.resolve_attachment) resolvers)
      store.attachments
  in
  let raw_characters =
    resolve_map
      (List.map (fun r -> r.resolve_character) resolvers)
      store.characters
  in
  let characters =
    IntMap.map
      (fun (ch : character_entry) : character_definition ->
        let vars = ref ch.var_configs in
        let skills = ref [] in
        List.iter
          (fun sid ->
            match IntMap.find_opt sid initiative_skills with
            | Some init_sk -> skills := !skills @ [ init_sk.skill ]
            | None -> (
                match IntMap.find_opt sid passive_skills with
                | Some pass_sk ->
                    StrMap.iter
                      (fun k v ->
                        if StrMap.mem k !vars then
                          raise
                            (Error.Data_error
                               (Printf.sprintf
                                  "Variable %s in passive skill %d overlaps \
                                   character %d"
                                  k sid ch.id));
                        vars := StrMap.add k v !vars)
                      pass_sk.var_configs;
                    skills := !skills @ pass_sk.skills
                | None ->
                    raise
                      (Error.Data_error
                         (Printf.sprintf "Skill %d not found for character %d"
                            sid ch.id))))
          ch.skill_ids;
        let associated_nightsouls_blessing =
          Option.bind ch.associated_nightsouls_blessing_id (fun eid ->
              IntMap.find_opt eid entities)
        in
        {
          id = ch.id;
          version = ch.version;
          tags = ch.tags;
          var_configs = !vars;
          skills = !skills;
          associated_nightsouls_blessing;
          enabled_lunar_reactions = ch.enabled_lunar_reactions;
          special_energy = ch.special_energy;
        })
      raw_characters
  in
  { extensions; characters; entities; attachments }
