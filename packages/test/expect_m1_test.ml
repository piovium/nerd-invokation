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

open Nerd_core

let%expect_test "pretty_stringify aligns nested cdr items" =
  let expr =
    S_expr.List
      [
        Str "leading-item";
        List
          [
            Str "first-arg";
            List [ Str "nested-call"; Str "value" ];
            List [ Str "another-call"; Str "value" ];
          ];
        List [ Str "second-arg"; Str "tail" ];
      ]
  in
  print_endline (S_expr.pretty_stringify expr);
  [%expect
    {|
    (leading-item (first-arg (nested-call value)
                             (another-call value))
                  (second-arg tail))
    |}]

let%expect_test "pretty_stringify only quotes strings when needed" =
  let expr =
    S_expr.List
      [
        Str "plain";
        Str "api.example.com";
        Str "+";
        Str "1.2.3";
        Str "hello world";
        Str "he said \"hi\"";
        Str "";
      ]
  in
  print_endline (S_expr.pretty_stringify expr);
  [%expect
    {| (plain api.example.com + "1.2.3" "hello world" "he said \"hi\"" "") |}]
