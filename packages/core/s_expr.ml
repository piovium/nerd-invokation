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

type t = Str of string | Num of float | List of t list [@@deriving eq, show]

let is_whitespace = function
  | ' ' | '\t' | '\n' | '\r' | '\x0b' | '\x0c' -> true
  | _ -> false

let is_delimiter c =
  is_whitespace c || c = '(' || c = ')' || c = '[' || c = ']' || c = '{'
  || c = '}' || c = ';'

let closing_of = function
  | '(' -> ')'
  | '[' -> ']'
  | '{' -> '}'
  | c -> invalid_arg (Printf.sprintf "Not an opening paren: %c" c)

let is_closing = function ')' | ']' | '}' -> true | _ -> false

(** Replicates JS `!isNaN(parseFloat(token))` check for leading number prefixes.
*)
let likes_number (token : string) : bool =
  let len = String.length token in
  let i = ref 0 in
  while !i < len && is_whitespace token.[!i] do
    incr i
  done;
  if !i >= len then false
  else
    let rest = String.sub token !i (len - !i) in
    if
      String.starts_with ~prefix:"Infinity" rest
      || String.starts_with ~prefix:"+Infinity" rest
      || String.starts_with ~prefix:"-Infinity" rest
    then true
    else
      let j = ref !i in
      if !j < len && (token.[!j] = '+' || token.[!j] = '-') then incr j;
      let has_digit = ref false in
      while !j < len && token.[!j] >= '0' && token.[!j] <= '9' do
        has_digit := true;
        incr j
      done;
      if !j < len && token.[!j] = '.' then (
        incr j;
        while !j < len && token.[!j] >= '0' && token.[!j] <= '9' do
          has_digit := true;
          incr j
        done);
      !has_digit

let parse_exact_js_number (token : string) : float option =
  let trimmed = String.trim token in
  if String.length trimmed = 0 then None
  else
    let has_ws =
      let found = ref false in
      for k = 0 to String.length trimmed - 1 do
        if is_whitespace trimmed.[k] then found := true
      done;
      !found
    in
    if has_ws then None
    else
      (* Reject OCaml-only syntax like "1_000", "nan", "inf", "infinity", trailing dot if invalid? Note "1." is valid in JS *)
      let lower = String.lowercase_ascii trimmed in
      if
        String.contains trimmed '_'
        || lower = "nan" || lower = "inf" || lower = "+inf" || lower = "-inf"
        || lower = "infinity" || lower = "+infinity" || lower = "-infinity"
      then None
      else
        match Float.of_string_opt trimmed with
        | Some f when Float.is_finite f -> Some f
        | _ -> None

let parse (input : string) : t =
  let len = String.length input in
  let i = ref 0 in
  let skip_whitespace () =
    while !i < len do
      let c = input.[!i] in
      if is_whitespace c then incr i
      else if c = ';' then
        while !i < len && input.[!i] <> '\n' do
          incr i
        done
      else i := !i + 0;
      (* break handled below *)
      if !i < len && (not (is_whitespace input.[!i])) && input.[!i] <> ';' then
        raise Exit
    done
  in
  let skip_ws () = try skip_whitespace () with Exit -> () in
  let rec parse_list () =
    let open_paren = input.[!i] in
    let close_paren = closing_of open_paren in
    incr i;
    let acc = ref [] in
    let done_list = ref false in
    while not !done_list do
      skip_ws ();
      if !i >= len then
        failwith
          (Printf.sprintf
             "Unexpected end of input: unclosed list started with '%c'."
             open_paren)
      else if input.[!i] = close_paren then (
        incr i;
        done_list := true)
      else if is_closing input.[!i] then
        failwith
          (Printf.sprintf
             "Unexpected character '%c' at position %d, expected closing \
              bracket for '%c'."
             input.[!i] !i open_paren)
      else acc := parse_value () :: !acc
    done;
    List (List.rev !acc)
  and parse_string () =
    let start = !i in
    incr i;
    let closed = ref false in
    while !i < len && not !closed do
      if input.[!i] = '"' then (
        let backslashes = ref 0 in
        let j = ref (!i - 1) in
        while !j > start && input.[!j] = '\\' do
          incr backslashes;
          decr j
        done;
        if !backslashes mod 2 = 0 then (
          incr i;
          closed := true)
        else incr i)
      else incr i
    done;
    let str_token = String.sub input start (!i - start) in
    if
      String.length str_token < 2
      || str_token.[String.length str_token - 1] <> '"'
    then failwith "Unexpected end of input: unclosed string literal.";
    match Yojson.Safe.from_string str_token with
    | `String s -> Str s
    | _ -> failwith "Invalid string literal."
  and parse_atom () =
    let start = !i in
    while !i < len && not (is_delimiter input.[!i]) do
      incr i
    done;
    let token = String.sub input start (!i - start) in
    if String.length token = 0 then failwith "Unexpected empty token.";
    let likes = likes_number token in
    match (likes, parse_exact_js_number token) with
    | true, Some n -> Num n
    | true, None ->
        failwith
          (Printf.sprintf "Invalid number format '%s' at position %d." token
             start)
    | false, _ -> Str token
  and parse_value () =
    skip_ws ();
    if !i >= len then failwith "Unexpected end of input.";
    let c = input.[!i] in
    if c = '(' || c = '[' || c = '{' then parse_list ()
    else if c = '"' then parse_string ()
    else parse_atom ()
  in
  if String.trim input = "" then
    failwith "Input is empty or contains only whitespace.";
  let result = parse_value () in
  skip_ws ();
  if !i < len then
    failwith
      (Printf.sprintf "Unexpected token at end of input: \"%s\""
         (String.sub input !i (len - !i)));
  result

let format_num (x : float) : string =
  if Float.is_nan x then "NaN"
  else if x = Float.infinity then "Infinity"
  else if x = Float.neg_infinity then "-Infinity"
  else if x = 0. then "0"
  else if Float.is_integer x && Float.abs x < 1e15 then Printf.sprintf "%.0f" x
  else
    let s = Printf.sprintf "%.15g" x in
    s

let json_quote_string (s : string) : string = Yojson.Safe.to_string (`String s)

let rec stringify = function
  | Str s -> json_quote_string s
  | Num n -> format_num n
  | List elems -> "(" ^ String.concat " " (List.map stringify elems) ^ ")"

let can_be_bare (s : string) : bool =
  if String.length s = 0 then false
  else if s.[0] = '"' || s.[0] = '\'' then false
  else
    let bad = ref false in
    for k = 0 to String.length s - 1 do
      let c = s.[k] in
      if is_delimiter c || c = '"' || c = '\\' then bad := true
    done;
    if !bad then false else not (likes_number s)

let stringify_atom = function
  | Num n -> format_num n
  | Str s -> if can_be_bare s then s else json_quote_string s
  | List _ -> failwith "Not an atom"

let pretty_stringify (expr : t) : string =
  let rec format current column =
    match current with
    | (Str _ | Num _) as atom -> stringify_atom atom
    | List [] -> "()"
    | List items
      when List.for_all (function List _ -> false | _ -> true) items ->
        "("
        ^ String.concat " "
            (List.map (fun item -> format item (column + 1)) items)
        ^ ")"
    | List (head :: rest) -> (
        match head with
        | (Str _ | Num _) as atom_head -> (
            let head_text = stringify_atom atom_head in
            match rest with
            | [] -> "(" ^ head_text ^ ")"
            | first_arg :: rest_args ->
                let cont_col = column + 1 + String.length head_text + 1 in
                let cont_indent = String.make cont_col ' ' in
                let first_text = format first_arg cont_col in
                let rest_text =
                  List.map
                    (fun item -> "\n" ^ cont_indent ^ format item cont_col)
                    rest_args
                  |> String.concat ""
                in
                "(" ^ head_text ^ " " ^ first_text ^ rest_text ^ ")")
        | List _ ->
            let cont_col = column + 1 in
            let indent = String.make cont_col ' ' in
            let lines =
              List.map (fun item -> format item cont_col) (head :: rest)
            in
            "[" ^ String.concat ("\n" ^ indent) lines ^ "]")
  in
  format expr 0
