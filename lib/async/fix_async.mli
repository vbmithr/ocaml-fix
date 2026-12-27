(*---------------------------------------------------------------------------
   Copyright (c) 2019 Vincent Bernardoff. All rights reserved.
   Distributed under the ISC license, see terms at the end of the file.
  ---------------------------------------------------------------------------*)

open Core
open Async
open Fixprotocol

val ptime_of_time_ns : Time_ns.t -> Ptime.t

type ('r, 'w) t = {r: 'r Pipe.Reader.t; w: 'w Pipe.Writer.t}

(** Over plain TCP, to the host and port of the URL. There is no TLS: an [https] or
    [wss] URL is refused. *)
val connect :
     ?history_size:int
  -> ?heartbeat:Time_ns.Span.t
  -> ?logon_fields:Field.t list
  -> ?logon_ts:Time_ns.t
  -> sid:string
  -> tid:string
  -> version:Fixtypes.Version.t
  -> of_fix:(Fixprotocol.t -> 'r)
  -> to_fix:('w -> Fixprotocol.t)
  -> Uri.t
  -> ('r, 'w) t Deferred.t

val with_connection :
     ?history_size:int
  -> ?heartbeat:Time_ns.Span.t
  -> ?logon_fields:Field.t list
  -> ?logon_ts:Time_ns.t
  -> sid:string
  -> tid:string
  -> version:Fixtypes.Version.t
  -> of_fix:(Fixprotocol.t -> 'r)
  -> to_fix:('w -> Fixprotocol.t)
  -> f:('r Pipe.Reader.t -> 'w Pipe.Writer.t -> 'a Deferred.t)
  -> Uri.t
  -> 'a Deferred.t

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
