(*---------------------------------------------------------------------------
   Copyright (c) 2019 Vincent Bernardoff. All rights reserved.
   Distributed under the ISC license, see terms at the end of the file.
  ---------------------------------------------------------------------------*)

open Rresult
open Astring
open Sexplib.Std
module Field = Field
open Fixtypes
open Ppx_yojson_conv_lib.Yojson_conv

type t =
  { version: Version.t
  ; typ: MsgType.t
  ; sid: string
  ; tid: string
  ; seqnum: int
  ; ts: Ptime.t option
  ; ftrees: ftree list }

and ftree = F of Field.t | H of hdr

and hdr = {field: Field.t; nbGroups: int; groups: ftree list list}
[@@deriving sexp, yojson]

let rec foldf f a = function
  | F x ->
      f a x
  | H {field; groups; _} ->
      let a = f a field in
      List.(fold_left (fold_left (foldf f)) a groups)

let fold f = List.fold_left (foldf f)

let iter f x = fold (fun () x -> f x) () x

let rec find x t =
  match t with
  | [] ->
      None
  | H {field; groups; _} :: h -> (
    match Field.find x field with
    | None -> (
      match find_groups x groups with None -> find x h | Some v -> Some v )
    | Some v ->
        Some v )
  | F y :: h -> (
    match Field.find x y with None -> find x h | Some v -> Some v )

and find_groups x groups =
  match groups with
  | [] ->
      None
  | h :: t -> (
    match find x h with Some v -> Some v | None -> find_groups x t )

let rec remove_toplevel x t =
  match t with
  | [] ->
      []
  | (H _ as h) :: t ->
      h :: remove_toplevel x t
  | (F y as h) :: t -> (
    match Field.find x y with None -> h :: remove_toplevel x t | Some _ -> t )

let rec rev t =
  List.fold_left
    (fun a -> function F _ as x -> x :: a | H h -> H (rev_hdr h) :: a)
    [] t

and rev_hdr hdr = {hdr with groups= List.rev_map rev hdr.groups}

let rec compare_field a b =
  match (a, b) with
  | H _, F _ ->
      1
  | F _, H _ ->
      -1
  | F a, F b ->
      Field.compare a b
  | H a, H b -> (
    match Field.compare a.field b.field with
    | 0 -> (
      match Int.compare a.nbGroups b.nbGroups with
      | 0 ->
          compare_fieldss a.groups b.groups
      | v ->
          v )
    | v ->
        v )

and compare_fields a b =
  match (a, b) with
  | [], [] ->
      0
  | _, [] ->
      1
  | [], _ ->
      -1
  | a :: _, b :: _ ->
      compare_field a b

and compare_fieldss a b =
  match (a, b) with
  | [], [] ->
      0
  | _, [] ->
      1
  | [], _ ->
      -1
  | a :: _, b :: _ ->
      compare_fields a b

let equal_field a b = compare_field a b = 0

let pp ppf t = Format.fprintf ppf "%a" Sexplib.Sexp.pp (sexp_of_t t)

let field_belongs_to_group (field : ftree) (Field.F (typ, _, _) : Field.t) =
  let deps =
    List.fold_left
      (fun a (k, vs) ->
        let module M = (val k : Field.FIELD) in
        match M.eq typ M.t with None -> a | Some _ -> vs )
      [] Field.repeating_groups
  in
  let find_typ typ =
    List.fold_left
      (fun a m ->
        let module M = (val m : Field.FIELD) in
        a || Option.is_some (M.eq M.t typ) )
      false deps
  in
  match field with
  | F (Field.F (typ, _, _)) ->
      find_typ typ
  | H {field= Field.F (typ, _, _); _} ->
      find_typ typ

let find_header_field f =
  let res = ref [] in
  try
    List.fold_left
      (fun a (x, y) ->
        let module M = (val x : Field.FIELD) in
        match Field.find M.t f with
        | None ->
            a
        | _ ->
            res := y ;
            raise_notrace Exit )
      [] Field.repeating_groups
  with Exit -> !res

let is_header_field x =
  match find_header_field x with
  | [] ->
      None
  | _ ->
      String.to_int (Field.value x)

let field x =
  match is_header_field x with
  | None ->
      F x
  | Some v ->
      H {field= x; nbGroups= v; groups= []}

let rec last = function [] -> None | [h] -> Some h | _ :: t -> last t

let rec foldf a x =
  match a with
  | [] | F _ :: _ ->
      field x :: a
  | H hdr :: r ->
      add_field (field x) r hdr

and add_field x r ({field; nbGroups; groups} as hdr) =
  match (field_belongs_to_group x field, groups) with
  | false, _ ->
      x :: H hdr :: r
  | _, [] ->
      H {hdr with groups= [[x]]} :: r
  | _, h :: h' :: t when List.(nbGroups = length t + 2 && length h = length h')
    ->
      x :: H hdr :: r
  | _, h :: t -> (
    match last h with
    | None ->
        assert false
    | Some e -> (
      match equal_field x e with
      | true ->
          H {hdr with groups= [x] :: groups} :: r
      | _ ->
          H {hdr with groups= (x :: h) :: t} :: r ) )

let create ?(version = Version.FIXT (1, 1)) ?ts ?(sid = "") ?(tid = "")
    ?(seqnum = 0) ?(fields = []) typ =
  let ftrees = List.fold_left foldf [] fields in
  {version; typ; sid; tid; seqnum; ts; ftrees}

let of_fields fields =
  let open R.Infix in
  match fields with
  | beginString :: bodyLength :: msgType :: fields ->
      R.of_option
        ~none:(fun () -> R.error_msg "missing BeginString")
        (Field.find Field.BeginString beginString)
      >>= fun version ->
      R.of_option
        ~none:(fun () -> R.error_msg "missing BodyLength")
        (Field.find Field.BodyLength bodyLength)
      >>= fun _ ->
      R.of_option
        ~none:(fun () -> R.error_msg "missing MsgType")
        (Field.find Field.MsgType msgType)
      >>= fun typ ->
      let ftrees = List.fold_left foldf [] fields in
      R.of_option
        ~none:(fun () -> R.error_msg "missing MsgSeqNum")
        (find Field.MsgSeqNum ftrees)
      >>= fun seqnum ->
      R.of_option
        ~none:(fun () -> R.error_msg "missing SenderCompID")
        (find Field.SenderCompID ftrees)
      >>= fun sid ->
      R.of_option
        ~none:(fun () -> R.error_msg "missing TargetCompID")
        (find Field.TargetCompID ftrees)
      >>= fun tid ->
      let ts = find Field.SendingTime ftrees in
      let ftrees = remove_toplevel Field.BeginString ftrees in
      let ftrees = remove_toplevel Field.BodyLength ftrees in
      let ftrees = remove_toplevel Field.MsgType ftrees in
      let ftrees = remove_toplevel Field.MsgSeqNum ftrees in
      let ftrees = remove_toplevel Field.SenderCompID ftrees in
      let ftrees = remove_toplevel Field.TargetCompID ftrees in
      let ftrees = remove_toplevel Field.SendingTime ftrees in
      let ftrees = rev ftrees in
      R.ok {version; typ; sid; tid; seqnum; ts; ftrees}
  | _ ->
      R.error_msg "missing standard header"

let serialize t {version; typ; sid; tid; seqnum; ts; ftrees} =
  let open Faraday in
  let effects = ref [] in
  let len = ref 0 in
  let sum = ref 0 in
  let k a b c =
    effects := a :: !effects ;
    len := !len + b ;
    sum := !sum + c
  in
  let write_kchar c = k (fun () -> write_char t c) 1 (Char.to_int c) in
  let add_field k tag value =
    let open Faraday in
    k
      (fun () ->
        write_string t tag ;
        write_char t '=' ;
        write_string t value ;
        write_char t '\x01' )
      (String.length tag + String.length value + 2)
      (Field.sum_string tag + Field.sum_string value + Char.to_int '=' + 1)
  in
  let serialize_field x = Field.serialize k t x ; write_kchar '\x01' in
  let inner () =
    let ftrees =
      match ts with
      | None ->
          ftrees
      | Some ts ->
          F (Field.SendingTime.create ts) :: ftrees
    in
    add_field k "35" @@ MsgType.to_string typ ;
    add_field k "49" sid ;
    add_field k "56" tid ;
    add_field k "34" (string_of_int seqnum) ;
    iter serialize_field ftrees
  in
  inner () ;
  add_field
    (fun e _ s ->
      sum := !sum + s ;
      e () )
    "8"
    (Version.to_string version) ;
  add_field
    (fun e _ s ->
      sum := !sum + s ;
      e () )
    "9" (String.of_int !len) ;
  add_field k "10" (Printf.sprintf "%03d" (!sum mod 256)) ;
  List.fold_right (fun e () -> e ()) !effects ()

(*---------------------------------------------------------------------------
   Copyright (c) 2019 Vincent Bernardoff

   Permission to use, copy, modify, and/or distribute this software for any
   purpose with or without fee is hereby granted, provided that the above
   copyright notice and this permission notice appear in all copies.

   THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
   WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
   MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
   ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
   WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
   ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
   OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
  ---------------------------------------------------------------------------*)
