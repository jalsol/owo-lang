open Core

let diagnostic location message =
  Printf.eprintf "%s: %s\n" location message;
  exit 1

let build file () =
  try Build.run file with
  | Owo_compiler.Source.Error (span, message) ->
      diagnostic (Owo_compiler.Source.location span) message
  | Build.Link_error message | Sys_error message | Invalid_argument message ->
      diagnostic file message
  | Core_unix.Unix_error (error, action, path) ->
      diagnostic file
        (Printf.sprintf "%s %s: %s" action path (Core_unix.Error.message error))

let build_command =
  let open Command.Param in
  Command.basic
    ~summary:"Build a native executable alongside its OwO source"
    (map (anon ("PATH.owo" %: Filename_unix.arg_type)) ~f:build)

let () =
  Command.group ~summary:"The OwO native compiler" ["build", build_command]
  |> Command_unix.run
