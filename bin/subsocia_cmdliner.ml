(* Copyright (C) 2015--2020  Petter A. Urkedal <paurkedal@gmail.com>
 *
 * This library is free software; you can redistribute it and/or modify it
 * under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or (at your
 * option) any later version, with the LGPL-3.0 Linking Exception.
 *
 * This library is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Lesser General Public
 * License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * and the LGPL-3.0 Linking Exception along with this library.  If not, see
 * <http://www.gnu.org/licenses/> and <https://spdx.org>, respectively.
 *)

open Subsocia_common
open Subsocia_selector

module Arg = struct
  include Cmdliner.Arg

  let ptime =
    let parser s =
      let s =
        if not (String.length s = 19 && s.[10] = 'T') then s else
        (match Ptime_clock.current_tz_offset_s () with
         | None -> s
         | Some off ->
            let sgn, off = if off < 0 then '-', -off else '+', off in
            Printf.sprintf "%s%c%02d:%02d" s sgn (off / 3600) (off / 60 mod 60))
      in
      (match Ptime.of_rfc3339 ~strict:false s |> Ptime.rfc3339_error_to_msg with
       | Ok (t, _, _) -> Ok t
       | Error (`Msg msg) -> Error msg)
    in
    let pp = Ptime.pp_rfc3339 ~space:false () in
    Conv.make ~docv:"TIME" ~parser ~pp ()

  let value_type =
    let parser s =
      try Ok (Type.any_of_string s) with Invalid_argument msg -> Error msg
    in
    let pp fmtr (Type.Any vt) =
      Format.pp_print_string fmtr (Type.to_string vt)
    in
    Conv.make ~docv:"TYPE" ~parser ~pp ()

  let multiplicity =
    let parser s =
      try Ok (Multiplicity.of_string s)
      with Invalid_argument msg -> Error msg
    in
    let pp fmtr mu = Format.pp_print_string fmtr (Multiplicity.to_string mu) in
    Conv.make ~docv:"MULTIPLICITY" ~parser ~pp ()

  let selector =
    let parser s =
      try Ok (selector_of_string s)
      with Invalid_argument msg -> Error msg
    in
    let pp fmtr sel = Format.pp_print_string fmtr (string_of_selector sel) in
    Conv.make ~docv:"SELECTOR" ~parser ~pp ()

  let add_selector =
    let parser s =
      try Ok (add_selector_of_selector (selector_of_string s))
      with Invalid_argument msg -> Error msg
    in
    let pp fmtr sel =
      Format.pp_print_string fmtr
        (string_of_selector (selector_of_add_selector sel))
    in
    Conv.make ~docv:"ADD-SELECTOR" ~parser ~pp ()

  let delete_selector =
    let parser s =
      try Ok (delete_selector_of_selector (selector_of_string s))
      with Invalid_argument msg -> Error msg
    in
    let pp fmtr sel =
      Format.pp_print_string fmtr
        (string_of_selector (selector_of_delete_selector sel))
    in
    Conv.make ~docv:"DELETE-SELECTOR" ~parser ~pp ()

  let disable_transaction =
    let doc =
      "Commit changes one at a time instead of as a single transaction."
    in
    value & flag & info ~doc ["disable-transaction"]
end
