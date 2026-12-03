(*---------------------------------------------------------------------------
   Copyright (c) 2019 Vincent Bernardoff. All rights reserved.
   Distributed under the ISC license, see terms at the end of the file.
  ---------------------------------------------------------------------------*)

open Core
open Async
module Time_ns = Time_ns_unix
open Fixprotocol
open Fix_async_raw

module BoundedIntMap : sig
  type 'a t [@@deriving sexp_of]

  val empty : int -> 'a t

  val add : 'a t -> key:int -> data:'a -> 'a t

  (* val find : 'a t -> int -> 'a option *)
end = struct
  type 'a t = {m: 'a Int.Map.t; length: int} [@@deriving sexp_of]

  let empty length = {m= Int.Map.empty; length}

  let add ({m; length} as t) ~key ~data =
    match Map.add m ~key ~data with
    | `Duplicate ->
        t
    | `Ok m ->
        if Map.length m < length then {t with m}
        else
          let m = Map.(remove m (fst (min_elt_exn m))) in
          {t with m}

  (* let find { m ; _ } k = Int.Map.find m k *)
end

module State = struct
  type t =
    { r: Fixprotocol.t Pipe.Reader.t
    ; w: Fixprotocol.t Pipe.Writer.t
    ; sid: string
    ; tid: string
    ; version: Fixtypes.Version.t
    ; closed: unit Ivar.t
    ; condition: status Condition.t
    ; mutable status: status
    ; mutable history: Fixprotocol.t BoundedIntMap.t
    ; mutable last_received: Time_ns.t
    ; mutable last_sent: Time_ns.t
    ; mutable count: int }

  and status = Authenticating | Authenticated | Closing | Closed
  [@@deriving sexp_of]

  let create ~history_size ~sid ~tid version r w =
    { r
    ; w
    ; sid
    ; tid
    ; version
    ; closed= Ivar.create ()
    ; condition= Condition.create ()
    ; status= Authenticating
    ; history= BoundedIntMap.empty history_size
    ; last_received= Time_ns.epoch
    ; last_sent= Time_ns.epoch
    ; count= 1 }

  let _pp_status ppf t = Sexp.pp ppf (sexp_of_status t)

  let _pp ppf t = Sexp.pp ppf (sexp_of_t t)
end

let reject ?reason:_ ?text:_ rsn =
  Fixprotocol.create ~fields:[Field.RefSeqNum.create rsn] Fixtypes.MsgType.Reject

let ptime_of_time_ns t =
  Option.value_exn
    (Ptime.of_float_s
       (Int63.to_float (Time_ns.to_int63_ns_since_epoch t) *. 1e-9) )

let time_ns_of_ptime t =
  Time_ns.of_int63_ns_since_epoch (Int63.of_float (Ptime.to_float_s t *. 1e9))

let logon ?ts ~heartbeat ~logon_fields () =
  let fields =
    Field.HeartBtInt.create (Time_ns.Span.to_int_sec heartbeat) :: logon_fields
  in
  let ts = Option.map ts ~f:ptime_of_time_ns in
  Fixprotocol.create ?ts ~fields Fixtypes.MsgType.Logon

let send_msg ({State.count; w; version; sid; tid; status; _} as st) msg =
  match (status, msg.typ) with
  | Authenticating, Logon | Closing, Logout | Authenticated, _ ->
      st.last_sent <-
        Option.value_map ~default:(Time_ns.now ()) ~f:time_ns_of_ptime msg.ts ;
      let ts = Option.value ~default:(ptime_of_time_ns st.last_sent) msg.ts in
      let msg = {msg with version; sid; tid; seqnum= count; ts= Some ts} in
      st.history <- BoundedIntMap.add st.history ~key:count ~data:msg ;
      st.count <- succ st.count ;
      Pipe.write w msg
  | _ ->
      Deferred.unit

let mk_client_write ~monitor st to_fix =
  let pull m =
    try_with (fun () -> send_msg st (to_fix m))
    >>= function
    | Error exn ->
        Monitor.send_exn monitor exn ;
        Deferred.unit
    | Ok () ->
        Deferred.unit
  in
  Pipe.create_writer (Pipe.iter ~f:pull)

let filter_messages st w of_fix m =
  st.State.last_received <- Time_ns.now () ;
  match (m.typ, st.status) with
  | Logon, Authenticating ->
      st.status <- Authenticated ;
      Condition.broadcast st.condition Authenticated ;
      Pipe.write_if_open w (of_fix m)
  | Logout, Closing ->
      (* End of connection, cleaning up *)
      Log.debug (fun m -> m "Logout response received") ;
      Condition.broadcast st.condition Closed ;
      Deferred.unit
  | Reject, _ | Logout, _ ->
      Log.debug (fun m -> m "Logout request received") ;
      send_msg st (Fixprotocol.create Fixtypes.MsgType.Logout)
      >>= fun () ->
      st.status <- Closed ;
      Pipe.close w ;
      Deferred.unit
  | _, Closing | _, Closed ->
      Deferred.unit
  | Heartbeat, Authenticated ->
      (* Got a heartbeat, do nothing *)
      Deferred.unit
  | TestRequest, Authenticated ->
      let fields =
        match Fixprotocol.find Field.TestReqID m.ftrees with
        | None ->
            []
        | Some a ->
            [Field.TestReqID.create a]
      in
      send_msg st (Fixprotocol.create ~fields Fixtypes.MsgType.Heartbeat)
  | ResendRequest, Authenticated -> (
      (* TODO implement *)
      let bsn = Fixprotocol.find Field.BeginSeqNo m.ftrees in
      let esn = Fixprotocol.find Field.EndSeqNo m.ftrees in
      match (bsn, esn) with
      | Some _, Some _ ->
          send_msg st (reject m.seqnum)
      | _ ->
          send_msg st (reject m.seqnum) )
  | _, Authenticated ->
      Pipe.write_if_open w (of_fix m)
  | _ ->
      assert false

let mk_client_read ~monitor st of_fix =
  let onMsg pw msg =
    try_with (fun () -> filter_messages st pw of_fix msg)
    >>= function
    | Error exn ->
        Monitor.send_exn monitor exn ;
        Deferred.unit
    | Ok () ->
        Deferred.unit
  in
  Pipe.create_reader ~close_on_exception:false (fun pw ->
      Pipe.iter st.r ~f:(onMsg pw) )

let watchdog ?(txTime = Time_ns.Span.of_int_sec 3)
    ({State.last_received; last_sent; _} as st) heartbeat =
  let open Time_ns in
  let now = now () in
  let span_last_received = diff now last_received in
  let span_last_sent = diff now last_sent in
  Log_async.debug (fun m ->
      m "watchdog %a %a" Span.pp span_last_received Span.pp span_last_sent )
  >>= fun () ->
  if Span.(span_last_received > scale_int heartbeat 2 + txTime) then (
    (* close connection *)
    Pipe.close_read st.r ;
    Pipe.close st.w ;
    Deferred.unit )
  else if Span.(span_last_sent > heartbeat) then
    send_msg st (Fixprotocol.create Fixtypes.MsgType.Heartbeat)
  else if Span.(span_last_received > heartbeat + txTime) then
    send_msg st (Fixprotocol.create Fixtypes.MsgType.TestRequest)
  else Deferred.unit

let cleanup st client_read client_write =
  let do_cleanup () =
    Log_async.warn (fun m -> m "connect: closing")
    >>= fun () ->
    st.State.status <- Closing ;
    don't_wait_for
      ( Condition.wait st.condition
      >>= fun _cond ->
      Pipe.close client_write ;
      Pipe.close_read client_read ;
      Deferred.unit ) ;
    send_msg st (Fixprotocol.create Fixtypes.MsgType.Logout)
  in
  match st.status with
  | Closing | Closed ->
      Deferred.unit
  | Authenticated ->
      do_cleanup ()
  | Authenticating ->
      Condition.wait st.condition >>= fun _ -> do_cleanup ()

type ('r, 'w) t = {r: 'r Pipe.Reader.t; w: 'w Pipe.Writer.t}

let connect ?(history_size = 10) ?(heartbeat = Time_ns.Span.of_int_sec 30)
    ?(logon_fields = []) ?logon_ts ~sid ~tid ~version ~of_fix ~to_fix uri =
  connect uri
  >>= fun (r, w) ->
  let st = State.create ~history_size ~sid ~tid version r w in
  send_msg st (logon ?ts:logon_ts ~heartbeat ~logon_fields ())
  >>= fun () ->
  let stop = Deferred.any_unit Pipe.[closed r; closed w] in
  Clock_ns.every' ~continue_on_error:false ~stop (Time_ns.Span.of_int_sec 5)
    (fun () ->
      match st.status with
      | Authenticated ->
          watchdog st heartbeat
      | _ ->
          Deferred.unit ) ;
  let monitor = Monitor.create () in
  let client_read = mk_client_read ~monitor st of_fix in
  let client_write = mk_client_write ~monitor st to_fix in
  don't_wait_for
    ( Deferred.any Pipe.[closed client_read; closed client_write]
    >>= fun () -> cleanup st client_read client_write ) ;
  let log_exn exn = Log.err (fun m -> m "%a" Exn.pp exn) in
  Monitor.detach_and_iter_errors monitor ~f:log_exn ;
  return {r= client_read; w= client_write}

let with_connection ?history_size ?heartbeat ?logon_fields ?logon_ts ~sid ~tid
    ~version ~of_fix ~to_fix ~f uri =
  connect ?history_size ?heartbeat ?logon_fields ?logon_ts ~sid ~tid ~version
    ~of_fix ~to_fix uri
  >>= fun {r; w} ->
  Monitor.protect
    (fun () -> f r w)
    ~finally:(fun () -> Pipe.close w ; Pipe.close_read r ; Deferred.unit)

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
