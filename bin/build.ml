open Core
open Owo_compiler

exception Link_error of string

let absolute path =
  if Filename.is_relative path then Filename.concat (Sys_unix.getcwd ()) path else path

let executable_path () =
  let executable = Sys_unix.executable_name in
  if String.contains executable '/' then absolute executable
  else
    let path = Sys.getenv "PATH" |> Option.value ~default:"" in
    String.split path ~on:':'
    |> List.find_map ~f:(fun directory ->
           let candidate = absolute (Filename.concat directory executable) in
           Option.some_if (Sys_unix.file_exists_exn candidate) candidate)
    |> Option.value ~default:(absolute executable)

let runtime () =
  let find executable =
    let bin_dir = Filename.dirname executable in
    let installed = Filename.concat bin_dir "../lib/owo/runtime" in
    (* Dune can run the compiler directly from its build directory. *)
    let local = Filename.concat bin_dir "../runtime" in
    let local_interfaces =
      [ Filename.concat local ".owo_runtime.objs/byte";
        Filename.concat local ".owo_runtime.objs/native" ]
    in
    [ ([installed], installed); (local_interfaces, local) ]
    |> List.find_map ~f:(fun (include_dirs, library_dir) ->
           let archive = Filename.concat library_dir "owo_runtime.cmxa" in
           Option.some_if (Sys_unix.file_exists_exn archive) (include_dirs, archive))
  in
  let executable = executable_path () in
  match find executable with
  | Some runtime -> runtime
  | None ->
      match find (Filename_unix.realpath executable) with
      | Some runtime -> runtime
      | None -> raise (Link_error "OwO runtime archive not found")

let with_build_directory parent work =
  let directory = Core_unix.mkdtemp (Filename.concat parent ".owo-build-") in
  Exn.protect
    ~finally:(fun () ->
      Sys_unix.ls_dir directory
      |> List.iter ~f:(fun name -> Sys_unix.remove (Filename.concat directory name));
      Core_unix.rmdir directory)
    ~f:(fun () -> work directory)

let link source executable =
  let include_dirs, archive = runtime () in
  let includes = List.concat_map include_dirs ~f:(fun directory -> ["-I"; directory]) in
  let args =
    ["ocamlopt"; "-package"; "core,zarith"; "-linkpkg"]
    @ includes @ [archive; source; "-o"; executable]
  in
  let open Core_unix in
  let process =
    create_process_with_fds ~prog:"ocamlfind" ~args
      ~stdin:(Use_this stdin) ~stdout:(Use_this stdout) ~stderr:(Use_this stderr) ()
  in
  match waitpid process.pid with
  | Ok () -> ()
  | Error (`Exit_non_zero code) ->
      raise (Link_error (Printf.sprintf "native link failed (exit %d)" code))
  | Error (`Signal signal) ->
      raise (Link_error (Printf.sprintf "native linker interrupted (%s)" (Signal.to_string signal)))

let run file =
  let output =
    match Filename.chop_suffix_opt ~suffix:".owo" file with
    | Some path when not (String.equal (Filename.basename file) ".owo") -> absolute path
    | _ -> invalid_arg "expected a source file with the .owo suffix"
  in
  let program =
    Stdio.In_channel.with_file file ~f:(fun channel ->
        Frontend.parse file (Lexing.from_channel channel))
  in
  with_build_directory (Filename.dirname output) (fun directory ->
      let source = Filename.concat directory "program.ml" in
      let binary = Filename.concat directory "program.exe" in
      Stdio.Out_channel.write_all source ~data:(Emitter.program program);
      link source binary;
      Core_unix.rename ~src:binary ~dst:output)
