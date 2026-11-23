module T = Forester_core.Types
module V = Forester_core.Value
module Plugin = Forester_compiler.Plugin
module Read = Eio.Buf_read
module Write = Eio.Buf_write

let binary_name = "forester_ocaml_plugin_server"

let log_file = "forester_ocaml_plugin.log"

(* Upper bound on the size of a phrase or of its output. *)
let max_message_size = 64 * 1024 * 1024

(* Messages are strings prefixed by their length, as a big-endian uint64. *)
let read_string =
  Read.bind Read.BE.uint64 @@ fun size -> Read.take (Int64.to_int size)

let write_string write msg =
  let len = Int64.of_int @@ String.length msg in
  Write.BE.uint64 write len ;
  Write.string write msg

let trim_opt str =
  let str = String.trim str in
  if String.length str = 0 then None else Some str

let pre str = T.prim `Pre (T.Content [T.Text str])

let code_block (snippet : string) (stdout : string option)
    (output : string option) =
  let maybe_stdout = Option.bind stdout trim_opt |> Option.map pre in
  let maybe_output = Option.bind output trim_opt |> Option.map pre in
  [pre (String.trim snippet)]
  @ Option.to_list maybe_output
  @ Option.to_list maybe_stdout

type options = { no_stdout : bool; no_echo : bool; silent : bool }

let parse_options (opt : V.t) =
  let of_list opts =
    let unknown =
      List.filter
        (fun opt -> not (List.mem opt [""; "no-stdout"; "no-echo"; "silent"]))
        opts
    in
    match unknown with
    | [] ->
        Ok
          { no_stdout = List.mem "no-stdout" opts;
            no_echo = List.mem "no-echo" opts;
            silent = List.mem "silent" opts
          }
    | _ ->
        Error
          (Printf.sprintf
             "unknown option(s) %s; expected a comma-separated list of \
              no-stdout, no-echo and silent"
             (String.concat ", " unknown))
  in
  match opt with
  | V.Content (T.Content []) -> of_list []
  | V.Content (T.Content [T.Text text]) ->
      of_list (List.map String.trim (String.split_on_char ',' text))
  | _ ->
      Format.kasprintf
        Result.error
        "expected options formatted as text, got %a"
        V.pp
        opt

(* The phrase may be split into several text nodes, e.g. around verbatim
   fragments. *)
let phrase_of_content (content : T.content) =
  let rec loop acc = function
    | [] -> Some (String.concat "" (List.rev acc))
    | (T.Text txt | T.CDATA txt) :: rest -> loop (txt :: acc) rest
    | _ -> None
  in
  loop [] (T.extract_content content)

let open_log env ~sw =
  let path = Eio.Path.(Eio.Stdenv.cwd env / log_file) in
  let flow =
    Eio.Path.open_out ~sw ~append:true ~create:(`If_missing 0o644) path
  in
  fun str -> Eio.Flow.copy_string (str ^ "\n") flow

(* Log every line of [reader] until it is closed. *)
let forward_lines ~sw ~log ~prefix reader =
  Eio.Fiber.fork_daemon ~sw @@ fun () ->
  let rec loop () =
    match Read.line reader with
    | line ->
        log (prefix ^ line) ;
        loop ()
    | exception (End_of_file | Read.Buffer_limit_exceeded | Eio.Io _) -> ()
  in
  loop () ;
  `Stop_daemon

(* Each instance gets its own server, hence its own toplevel. The server is
   killed when [sw] is released, i.e. once the tree is evaluated. *)
let spawn_server ~env ~sw ~log =
  let proc_mgr = Eio.Stdenv.process_mgr env in
  let (server_stdout, stdout) = Eio_unix.pipe sw in
  let (server_stderr, stderr) = Eio_unix.pipe sw in
  match Eio.Process.spawn ~sw proc_mgr ~stdout ~stderr [binary_name] with
  | exception Eio.Io (err, _) ->
      Format.kasprintf
        Result.error
        "could not start %s (is it installed and in PATH?): %a"
        binary_name
        Eio.Exn.pp_err
        err
  | _process -> (
      (* Close our copy of the write ends, so that reading sees the end of the
         stream if the server dies. *)
      Eio.Flow.close stdout ;
      Eio.Flow.close stderr ;
      let from_stdout = Read.of_flow ~max_size:(1024 * 1024) server_stdout in
      let from_stderr = Read.of_flow ~max_size:(1024 * 1024) server_stderr in
      forward_lines ~sw ~log ~prefix:"server stderr: " from_stderr ;
      (* The greeting tells which port the server listens on. *)
      match Read.line from_stdout with
      | exception End_of_file ->
          Error
            (Printf.sprintf
               "%s exited before it started listening; see %s"
               binary_name
               log_file)
      | greeting -> (
          forward_lines ~sw ~log ~prefix:"server: " from_stdout ;
          match
            Scanf.sscanf_opt
              greeting
              "forester_ocaml_plugin_server: listening on port %d%!"
              Fun.id
          with
          | None ->
              Error
                (Printf.sprintf "unexpected greeting from server: %S" greeting)
          | Some port -> Ok port))

let plugin : Plugin.t =
 fun { env; sw } ->
  let log = open_log env ~sw in
  Result.bind (spawn_server ~env ~sw ~log) @@ fun port ->
  let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
  log @@ Format.asprintf "Connecting to server at %a" Eio.Net.Sockaddr.pp addr ;
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) addr in
  let from_server = Read.of_flow flow ~max_size:max_message_size in
  let execute text =
    Write.with_flow flow (fun to_server -> write_string to_server text) ;
    let captured_stdout = read_string from_server in
    let captured_stderr = read_string from_server in
    let output = read_string from_server in
    (captured_stdout, captured_stderr, output)
  in
  let step : Plugin.step = function
    | [opt; V.Content code] -> (
        Result.bind (parse_options opt) @@ fun { no_stdout; no_echo; silent } ->
        match phrase_of_content code with
        | None -> Error "expected the phrase to be plain text"
        | Some text -> (
            match execute text with
            | exception (End_of_file | Eio.Io _) ->
                Error
                  (Printf.sprintf
                     "lost connection to the OCaml toplevel; see %s"
                     log_file)
            | (captured_stdout, captured_stderr, output) ->
                if String.length captured_stderr <> 0 then
                  log
                    (Printf.sprintf
                       "while processing %S: stderr = %S"
                       text
                       captured_stderr) ;
                if silent then Ok (V.Content (T.Content []))
                else
                  Ok
                    (V.Content
                       (T.Content
                          (code_block
                             text
                             (if no_stdout then None else Some captured_stdout)
                             (if no_echo then None else Some output))))))
    | args ->
        Format.kasprintf
          Result.error
          "expected options and a phrase, got %a"
          (Fmt.Dump.list V.pp)
          args
  in
  Ok { Plugin.step_arity = 2; step }

let () = Plugin.register "ocaml" plugin
