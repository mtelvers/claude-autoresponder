(** Runs Claude Code in a Docker container and captures the response. *)

type result = {
  response : string;
  session_id : string option;
  cost_usd : float;
}

let parse_json output =
  let open Yojson.Basic.Util in
  let opt_string json field =
    try json |> member field |> to_string
    with Type_error _ -> ""
  in
  let opt_float json field =
    try json |> member field |> to_float
    with Type_error _ -> 0.0
  in
  match Yojson.Basic.from_string output with
  | json ->
    let sid = opt_string json "session_id" in
    {
      response = opt_string json "result";
      session_id = if sid = "" then None else Some sid;
      cost_usd = opt_float json "cost_usd";
    }
  | exception e ->
    Logs.err (fun m ->
      m "Failed to parse Claude JSON output: %s" (Printexc.to_string e));
    { response = output; session_id = None; cost_usd = 0.0 }

let run ~(config : Config.t) ?session_id prompt =
  Eio_unix.run_in_systhread (fun () ->
    let uid = string_of_int (Unix.getuid ()) in
    let gid = string_of_int (Unix.getgid ()) in
    let docker_args = Array.of_list config.claude.docker_args in
    let args =
      Array.concat
        [
          [|
            "docker"; "run"; "--rm";
            "--user"; uid ^ ":" ^ gid;
            "-v"; config.claude.claude_dir ^ ":/home/mtelvers/.claude";
            "-v"; config.claude.claude_dir ^ "/.claude.json:/home/mtelvers/.claude.json";
            "-v"; config.claude.work_dir ^ ":/work";
          |];
          docker_args;
          [|
            config.claude.docker_image;
            "claude";
            "--output-format"; "json";
            "--dangerously-skip-permissions";
          |];
        ]
    in
    let resume_args =
      match session_id with
      | Some id -> [| "--resume"; id |]
      | None -> [||]
    in
    let extra = Array.of_list config.claude.extra_args in
    let prompt_args = [| "-p"; prompt |] in
    let full_args =
      Array.concat [ args; resume_args; extra; prompt_args ]
    in
    Logs.info (fun m ->
      m "Running Claude: %s" (String.concat " " (Array.to_list full_args)));
    let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
    let pid =
      Unix.create_process "docker" full_args Unix.stdin stdout_write
        Unix.stderr
    in
    Unix.close stdout_write;
    let output = Net_util.read_all stdout_read in
    let _pid, status = Unix.waitpid [] pid in
    (match status with
     | Unix.WEXITED 0 -> ()
     | Unix.WEXITED n ->
       Logs.warn (fun m -> m "Claude exited with code %d" n)
     | _ -> Logs.warn (fun m -> m "Claude terminated abnormally"));
    parse_json output)
