open Core
open Async
open Fixprotocol

let src = Logs.Src.create "fix.async"

module Log = (val Logs.src_log src : Logs.LOG)

module Log_async = (val Logs_async.src_log src : Logs_async.LOG)

let write_iovecs w iovecs =
  let nbWritten =
    List.fold_left iovecs ~init:0 ~f:(fun a ({Faraday.len; _} as iovec) ->
        Writer.schedule_iovec w (Obj.magic iovec) ;
        a + len )
  in
  `Ok nbWritten

let flush stream w =
  Faraday_async.serialize stream
    ~yield:(fun _ -> Scheduler.yield ())
    ~writev:(fun iovecs -> return (write_iovecs w iovecs))

let parse_f fields msg_write = function
  | Error e ->
      Error.raise e
  | Ok ((field, _) as e) -> (
    match Field.(find CheckSum field) with
    | None ->
        fields := e :: !fields ;
        Deferred.unit
    | Some chk -> (
      match int_of_string_opt chk with
      | None ->
          failwith "checksum is not an integer"
      | Some chk -> (
          let chk' =
            List.fold_left !fields ~init:0 ~f:(fun a (_, c) -> a + c)
          in
          if chk <> chk' mod 256 then failwith "checksum failed"
          else
            match Fixprotocol.of_fields (List.rev_map !fields ~f:fst) with
            | Error _ as e ->
                Fixtypes.Msg.get_exn e
            | Ok msg ->
                fields := [] ;
                Log_async.debug (fun m -> m "<- %a" pp msg)
                >>= fun () -> Pipe.write msg_write msg ) ) )

let mk_client_write ~monitor w =
  Pipe.create_writer (fun r ->
      Scheduler.within' ~monitor (fun () ->
          Pipe.iter r ~f:(fun msg ->
              let stream = Faraday.create 256 in
              Fixprotocol.serialize stream msg ;
              Faraday.close stream ;
              flush stream w
              >>= fun () -> Log_async.debug (fun m -> m "-> %a" Fixprotocol.pp msg) ) ) )

let mk_client_read ~monitor r =
  Pipe.create_reader ~close_on_exception:false (fun w ->
      Scheduler.within' ~monitor (fun () ->
          let fields = ref [] in
          let prsr =
            Angstrom.lift
              (Result.map_error ~f:(function `Msg m -> Error.of_string m))
              Field.parser
          in
          Deferred.Or_error.ok_exn
          @@ Deferred.Result.map_error ~f:Error.of_string
               (Angstrom_async.parse_many prsr (parse_f fields w) r) ) )

let where_to_connect uri =
  match (Uri.scheme uri, Uri.host uri, Uri.port uri) with
  | Some ("https" | "wss"), _, _ ->
      invalid_arg "fix-async: no TLS, connect through a TLS proxy"
  | _, Some host, Some port ->
      Tcp.Where_to_connect.of_host_and_port (Host_and_port.create ~host ~port)
  | _ -> invalid_arg "fix-async: a URL needs a host and a port"

let connect uri =
  Tcp.connect (where_to_connect uri)
  >>= fun (_, r, w) ->
  let monitor = Monitor.create () in
  let client_read = mk_client_read ~monitor r in
  let client_write = mk_client_write ~monitor w in
  let log_exn exn = Log.err (fun m -> m "%a" Exn.pp exn) in
  Monitor.detach_and_iter_errors monitor ~f:log_exn ;
  Monitor.detach_and_iter_errors (Writer.monitor w) ~f:log_exn ;
  don't_wait_for
    ( Deferred.all_unit Pipe.[closed client_read; closed client_write]
    >>= fun () -> Writer.close w >>= fun () -> Reader.close r ) ;
  return (client_read, client_write)
