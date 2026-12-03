(* How FIX times are read and written: the golden output in time.expected was
   recorded from the implementation that parsed with a regex library, and the
   hand-written parsers have to reproduce it. *)

open Fixtypes

let shown f x = try f x with _ -> "exception"

let tz_only s =
  match TZTimeOnly.parse s with
  | Ok t -> "ok " ^ TZTimeOnly.to_string t
  | Error (`Msg _) -> "error"

let timestamp s =
  match UTCTimestamp.parse s with
  | Ok t -> "ok " ^ Format.asprintf "%a" UTCTimestamp.pp t
  | Error (`Msg _) -> "error"

let time_inputs =
  [ "12:30Z"; "12:30:45Z"; "00:00Z"; "23:59:59Z"; "24:00Z"; "99:99:99Z"
  ; "12:30:60Z"; "12:30"; "12:30:45"; "1:30Z"; "12:30:45z"; "12:30+05"
  ; "12:30-05"; "12:30+05:30"; "12:30-05:30"; "12:30:45+05"; "12:30:45-05"
  ; "12:30:45+05:30"; "12:30:45-05:30"; "12:30:45+5"; "12:30:45+05:3"
  ; "12:30:45+0530"; "12:30:45+05:30:00"; "12:30:45 Z"; "12:30:45Z "; " 12:30:45Z"
  ; "12:30:45+00"; "12:30:45-00"; "12:30:45+00:30"; ""; "Z"; "12Z"; "12:Z"
  ; "ab:cd:efZ"; "12:30:45ZZ"; "12:30:45+05:30Z" ]

let timestamp_inputs =
  [ "20201203-12:34:56"; "20201203-12:34:56.789"; "20201203-12:34:56.5"
  ; "20201203-12:34:56.050"; "20201203-12:34:56.1234"; "20201203-12:34:56.000"
  ; "20201203-12:34:56."; "20201203-1:2:3"; "20201203-01:02:03"
  ; "20201303-12:34:56"; "20201232-12:34:56"; "20200229-12:34:56"
  ; "20210229-12:34:56"; "20201203-24:00:00"; "20201203-12:60:00"
  ; "20201203-12:34:60"; "20201203-12:34:61"; "20201203 12:34:56"
  ; "2020-12-03-12:34:56"; "20201203-12:34"; "20201203-12:34:56Z"
  ; "20201203-12:34:56.789Z"; "20201203-12:34:56.-5"; "20201203-12:34:-56"
  ; "202012030-12:34:56"; "2020120-12:34:56"; ""; "-"; "20201203-"
  ; " 20201203-12:34:56"; "20201203-12:34:56 "; "00010101-00:00:00"
  ; "99991231-23:59:59.999" ]

let () =
  print_endline "TZTimeOnly.parse";
  List.iter
    (fun s -> Printf.printf "%-22S %s\n" s (shown tz_only s))
    time_inputs;
  print_endline "UTCTimestamp.parse";
  List.iter
    (fun s -> Printf.printf "%-34S %s\n" s (shown timestamp s))
    timestamp_inputs;
  print_endline "Ptime.time_of_string through the sexp and yojson readers";
  List.iter
    (fun s ->
      let via f =
        shown
          (fun s ->
            Sexplib0.Sexp.to_string (Fixtypes.Ptime.sexp_of_time (f s)))
          s
      in
      Printf.printf "%-22S %s | %s\n" s
        (via (fun s ->
             Fixtypes.Ptime.time_of_sexp (Sexplib0.Sexp.Atom s)))
        (via (fun s -> Fixtypes.Ptime.time_of_yojson (`String s))))
    [ "12:30:45Z"; "12:30+05:30"; "12:30:45"; "bad" ]
