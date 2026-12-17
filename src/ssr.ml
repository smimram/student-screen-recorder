(** Main SSR server. *)

open Extlib

module HTML = struct
  include HTML

  let html ?(head="") body =
    let head = {|<link rel="stylesheet" href="/ssr.css" />|} ^ head in
    html ~head body
end

let m = Mutex.create ()

let check_string ?(max_length=1024) s =
  assert (not @@ String.starts_with ~prefix:"." s);
  assert (String.length s <= max_length);
  List.iter (fun c -> assert (not @@ String.contains s c)) ['/';'\\';'<';'>';'&';'\"';'\'']

(** Store screenshot. *)
let store ~student ~client ~event ~screenshot =
  let time = Unix.time () in
  (* Ensure that the event is valid. *)
  check_string event;
  if not @@ Event.exists event then failwith "Ignoring screenshot from %s, event %s does not exist." (Student.to_string student) event;
  if not (Event.valid time event) then failwith "Ignoring screenshot from %s, invalid time for event %s" (Student.to_string student) event;
  (* Ensure that the screenshot is not too big. *)
  assert (String.length screenshot <= 10*1024*1024);
  (* At least 5 sec to avoid being flooded. *)
  (
    match Last.find_opt student with
    | Some c -> if time < c.time +. 5. then failwith "Ignoring screenshot from %s, last was only %.02fs ago" (Student.to_string student) (time -. c.time)
    | None -> ()
  );
  let tm = Unix.localtime time in
  let filename =
    let canonize s =
      s
      |> String.trim
      |> String.lowercase_ascii
      |> String.space_to_dash
      |> (fun s -> check_string s; s)
    in
    let firstname = canonize @@ Student.firstname student in
    let lastname = canonize @@ Student.lastname student in
    Printf.sprintf "%s-%s-%04d%02d%02d-%02d%02d%02d.png" lastname firstname (tm.tm_year+1900) (tm.tm_mon+1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec
  in
  let dir = Filename.concat (Config.events ()) event in
  if Sys.file_exists dir then assert (Sys.is_directory dir) else Sys.mkdir dir 0o755;
  let full_filename = Filename.concat dir filename in
  let oc = open_out full_filename in
  output_string oc screenshot;
  close_out oc;
  Dream.log "Wrote %s" full_filename;
  let ip, port =
    match String.index_from_opt client 0 ':' with
    | Some n ->
       let ip = String.sub client 0 n in
       let n = n+1 in
       let port = String.sub client n (String.length client - n) |> int_of_string_opt |> Option.value ~default:0 in
       ip, port
    | None -> client, 0
  in
  (* TODO: per-event mutex? *)
  Mutex.protect m
    (fun () ->
      let csv = Filename.concat dir "screenshots.csv" in
      let header = not (Sys.file_exists csv) in
      Out_channel.with_open_gen [Open_wronly; Open_creat; Open_append] 0o644 csv
        (fun oc ->
          let csv = Csv.to_channel oc in
          if header then Csv.output_record csv ["Lastname"; "Firstname"; "Date"; "Time"; "IP"; "Port"; "Filename"];
          Csv.output_record csv
            [
              Student.lastname student;
              Student.firstname student;
              Printf.sprintf "%04d-%02d-%02d" (tm.tm_year+1900) (tm.tm_mon+1) tm.tm_mday;
              Printf.sprintf "%02d:%02d:%02d" tm.tm_hour tm.tm_min tm.tm_sec;
              ip;
              string_of_int port;
              filename
            ]
        );
    );
  Last.set ~time ~student ~ip ~port ~event ~filename:(Filename.concat event filename)

(** Handle screenshot upload. *)
let upload response =
  (* Printf.printf "request from %s\n%!" @@ Dream.client response; *)
  let headers = ["Access-Control-Allow-Origin", "*"] in
  match Dream.header response "content-type" with
  | Some content_type when String.starts_with ~prefix:"multipart/form-data" content_type ->
     (
       let%lwt parts = Dream.multipart ~csrf:false response in
       match parts with
       | `Ok fields ->
          Dream.log "Multipart form fields: %s" @@ (String.concat ", " @@ List.map fst fields);
          let firstname = List.assoc "firstname" fields |> List.hd |> snd in
          let lastname = List.assoc "lastname" fields |> List.hd |> snd in
          let student = Student.make ~firstname ~lastname in
          let event = List.assoc "event" fields |> List.hd |> snd in
          let screenshot = List.assoc "screenshot" fields |> List.hd |> snd in
          Dream.log "Form from %s (%s)" (Student.to_string student) event;
          store ~student ~client:(Dream.client response) ~event ~screenshot;
          Dream.respond ~headers "ok"
       | _ ->
          Dream.log "Invalid multipart";
          Dream.respond ~headers "invalid"
     )
  | Some content_type when String.starts_with ~prefix:"application/x-www-form-urlencoded" content_type ->
     (
       let%lwt form = Dream.form ~csrf:false response in
       match form with
       | `Ok fields ->
          Dream.log "Form fields: %s" (String.concat ", " @@ List.map fst fields);
          let firstname = List.assoc "firstname" fields in
          let lastname = List.assoc "lastname" fields in
          let student = Student.make ~firstname ~lastname in
          let event = List.assoc "event" fields in
          let screenshot = List.assoc "screenshot" fields in
          Dream.log "Form from %s (%s)" (Student.to_string student) event;
          store ~student ~client:(Dream.client response) ~event ~screenshot;
          Dream.respond ~headers "ok"
       | _ ->
          Dream.log "Invalid form";
          Dream.respond ~headers "invalid"
     )
  | Some _ ->
     failwith "unhandled content type"
  | None ->
     failwith "no content type"

let admin _ =
  let alive =
    let now = Unix.time () in
    List.map
      (fun (e, uu) ->
        let open Last in
        let uu = uu |> List.map (fun (u,l) -> Student.to_string u ^ Printf.sprintf " (since %ds, from %s:%d)" (int_of_float @@ Float.round (now -. l.time)) l.ip l.port) |> List.map HTML.li |> HTML.ol in
        let gone =
          let gone = Last.gone ~event:e () in
          if gone = [] then ""
          else
            HTML.p "Recently gone:"
            ^ (gone |> List.map (fun (u,l) -> Student.to_string u ^ Printf.sprintf " (since %ds, from %s:%d)" (int_of_float @@ Float.round (now -. l.time)) l.ip l.port) |> List.map HTML.li |> HTML.ul)
        in
        HTML.h2 e ^ uu ^ gone
      ) @@ Last.by_event ()
    |> String.concat "\n"
  in
  let warnings =
    let byip =
      Last.by_ip ()
      |> List.filter (fun (_,uu) -> List.length uu > 1)
    in
    let warnings =
      if byip = [] then "" else
        HTML.p "Students with same IP:" ^
          (
            List.map
              (fun (ip,uu) ->
                Printf.sprintf "%s: %s" ip (String.concat ", " @@ List.map Student.to_string uu)
              ) byip
            |> List.map HTML.li
            |> HTML.ul
          )
    in
    if warnings = "" then "" else HTML.h1 "Warnings" ^ warnings
  in
  let alive = HTML.h1 "Live students" ^ alive in
  let screenshots =
    List.map
      (fun (e, uu) ->
        let open Last in
        let uu = uu |> List.map (fun (u,l) -> HTML.div (HTML.a ~target:"_blank" ("screenshot/"^l.filename) (HTML.img ~width:"400" ("screenshot/"^l.filename)) ^ HTML.br () ^ Student.to_string u)) |> String.concat "\n" in
        HTML.h2 e ^ HTML.div ~style:"display: flex; flex-wrap: wrap; gap: 10px;" uu
      ) @@ Last.by_event ()
    |> String.concat "\n"
  in
  let screenshots = HTML.h1 "Live screenshots" ^ screenshots in
  let events =
    let events =
      Event.list ()
      |> List.map
           (fun event ->
             let l =
               Event.students event
               |> List.map
                    (fun s ->
                      let video = HTML.a ~class_:"button" (Printf.sprintf "video/%s/%s/%s" event (Student.lastname s) (Student.firstname s)) "video" in
                      let screenshots = HTML.a ~class_:"button" (Printf.sprintf "screenshots/%s/%s/%s" event (Student.lastname s) (Student.firstname s)) "screenshots" in
                      let live = HTML.a ~class_:"button" (Printf.sprintf "screenshot/%s/%s/%s" event (Student.lastname s) (Student.firstname s)) "live" in
                      String.concat " " [Student.to_string s; video; screenshots; live]
                    )
               |> List.map HTML.li
               |> HTML.ol
             in
             HTML.h2 event ^ l
           )
      |> String.concat "\n"
    in
    HTML.h1 "All events" ^ events
  in
  let system =
    let time = "Time: " ^ Time.to_string (Unix.time ()) in
    let disk =
      match Disk.usage !Config.data with
      | Some d ->
         let size = Disk.string_of_size in
         Printf.sprintf "Disk: %s used by data / %s remaining / %s total" (size d.used) (size d.available) (size d.total)
      | None -> "Disk: usage unavailable"
    in
    let cpu =
      match CPU.load () with
      | Some load ->
         let cores = CPU.cores () in
         Printf.sprintf "CPU: %.0f%% (load %.2f on %d cores)" (100. *. load /. float_of_int cores) load cores
      | None -> "CPU: load unavailable"
    in
    HTML.h1 "System" ^ HTML.ul (List.map HTML.li [disk; cpu; time])
  in
  let head = {|<meta http-equiv="refresh" content="60">|} in
  let links =
    List.map HTML.li
      [
        HTML.a "screenshots/" "All screenshots";
        HTML.a "test/" "Test";
      ]
    |> HTML.ul
  in
  let body = HTML.html ~head (links ^ warnings ^ alive ^ screenshots ^ events ^ system) in
  Dream.html body

let all_screenshots _ =
  let body =
    Event.list ()
    |> List.map
         (fun event ->
           let s =
             Sys.readdir (Event.dir event)
             |> Array.to_list
             |> List.filter (String.ends_with ~suffix:"png")
             |> List.sort compare
             |> List.map (fun f -> HTML.div (HTML.a ~target:"_blank" ("/admin/screenshot/"^event^"/"^f) (HTML.img ~width:"300" ("/admin/screenshot/"^event^"/"^f) ^ HTML.br () ^ f)))
             |> String.concat "\n"
           in
           let s = HTML.div ~style:"display: flex; flex-wrap: wrap; gap: 10px;" s in
           HTML.h2 event ^ s
         )
    |> String.concat "\n"
  in
  let body = HTML.html body in
  Dream.html body

(** Run a command and stream its output to the client, as a file. [input] can be
    used to write on the standard input of the command. *)
let export ~content_type ~filename ?(input=fun _ -> Lwt.return_unit) command =
  Dream.log "Executing: %s ..." (String.concat " " @@ List.filteri (fun i _ -> i < 30) command);
  let p = Lwt_process.open_process ("", Array.of_list command) in
  let stop () =
    p#terminate;
    let%lwt _ = p#close in
    Lwt.return_unit
  in
  (* The input is written in the background, since we have to read the output in the meantime. *)
  Lwt.async (fun () ->
      try%lwt
        let%lwt () = input p#stdin in
        Lwt_io.close p#stdin
      with
      | Unix.Unix_error (Unix.EPIPE, _, _) | Lwt_io.Channel_closed _ -> Lwt.return_unit (* the command has stopped *)
      | e ->
         Dream.error (fun log -> log "Could not write the input for %s: %s" filename (Printexc.to_string e));
         p#terminate;
         Lwt.return_unit);
  let read () = Lwt_io.read ~count:65536 p#stdout in
  (* We wait for the beginning of the output, in order to report an error if there is none. *)
  match%lwt read () with
  | "" ->
     let%lwt () = stop () in
     Dream.error (fun log -> log "Could not generate %s" filename);
     Dream.respond ~status:`Internal_Server_Error "The export failed, see the logs of the server."
  | data ->
     Dream.stream
       ~headers:[
         "Content-Type", content_type;
         "Content-Disposition", Printf.sprintf "attachment; filename=\"%s\"" filename;
       ]
       (fun stream ->
         let rec loop = function
           | "" ->
              let%lwt status = p#close in
              (* Dream has no way of signaling to the client that the file is incomplete. *)
              if status <> Unix.WEXITED 0 then Dream.error (fun log -> log "Generation of %s failed, the file is incomplete" filename);
              Dream.close stream
           | data ->
              (* Writing might block forever when the client disconnects. *)
              let%lwt () = Lwt_unix.with_timeout 120. (fun () -> Dream.write stream data) in
              let%lwt data = read () in
              loop data
         in
         Lwt.finalize (fun () -> loop data) stop)

(** Handle the export of the screenshots of a student. *)
let export_screenshots f request =
  let event = Dream.param request "event" in
  let lastname = Dream.param request "lastname" in
  let firstname = Dream.param request "firstname" in
  let student = Student.make ~firstname ~lastname in
  match List.filter Sys.file_exists @@ Event.student_screenshots event student with
  | [] -> Dream.respond ~status:`Not_Found "No screenshot found."
  | files -> f ~event ~student files

(** Smallest size in which all the given images fit. *)
let video_size files =
  let width, height = List.filter_map PNG.size files |> List.fold_left (fun (w,h) (w',h') -> max w w', max h h') (0, 0) in
  (* The encoder requires even dimensions, and we don't trust sizes too much since files come from students. *)
  let clamp m n = max 64 (min m n) / 2 * 2 in
  clamp 7680 width, clamp 4320 height

(** Generate the video of a student. *)
let video_stream =
  export_screenshots @@ fun ~event ~student files ->
  Dream.log "Generating video for %s in %s" (Student.to_string student) event;
  let width, height = video_size files in
  (* Screenshots can have various sizes: preserve the aspect ratio. *)
  let filter = Printf.sprintf "scale=%d:%d:force_original_aspect_ratio=decrease,pad=%d:%d:(ow-iw)/2:(oh-ih)/2,setsar=1" width height width height in
  let input oc =
    Lwt_list.iter_s
      (fun file ->
        let%lwt data = Lwt_io.with_file ~mode:Lwt_io.Input file Lwt_io.read in
        Lwt_io.write oc data)
      files
  in
  export ~content_type:"video/webm" ~filename:(Student.slug student ^ ".webm") ~input
    [
      "ffmpeg"; "-v"; "warning";
      "-framerate"; "1/10"; "-f"; "image2pipe"; "-i"; "-";
      "-vf"; filter;
      (* One keyframe per minute, so that we can seek. *)
      "-c:v"; "libsvtav1"; "-preset"; "10"; "-g"; "6"; "-pix_fmt"; "yuv420p";
      (* Less parallelism, in order to limit the memory usage. *)
      "-svtav1-params"; "lp=2";
      (* The duration cannot be added afterwards when streaming, so we announce it. *)
      "-metadata:s:v"; Printf.sprintf "DURATION=%d" (10 * List.length files);
      "-f"; "webm"; "-"
    ]

(** Page playing the video of a student, see static/video.js. *)
let video =
  export_screenshots @@ fun ~event ~student _ ->
  let body =
    HTML.h1 (Printf.sprintf "Video of %s (%s)" (Student.to_string student) event)
    ^ Printf.sprintf
{|<p id="status">Generating the video, this can take some time...</p>
<video id="video" controls></video>
<p><a id="download" class="button" download="%s.webm" hidden>Download</a></p>
<script src="/video.js"></script>|}
      (Student.slug student)
  in
  Dream.html @@ HTML.html body

let zip =
  export_screenshots @@ fun ~event ~student files ->
  Dream.log "Generating zip for %s in %s" (Student.to_string student) event;
  export ~content_type:"application/zip" ~filename:(Student.slug student ^ ".zip")
    (["zip"; "-q"; "-j"; "-"]@files)

let screenshots request =
  let event = Dream.param request "event" in
  let lastname = Dream.param request "lastname" in
  let firstname = Dream.param request "firstname" in
  List.iter check_string [event; lastname; firstname];
  let student = Student.make ~firstname ~lastname in
  let files = List.map Filename.basename @@ Event.student_screenshots event student in
  let screenshots =
    HTML.h1 (Printf.sprintf "Screenshots from %s %s (%s)" firstname lastname event) ^
    HTML.p (HTML.a ~class_:"button" (Printf.sprintf "/admin/zip/%s/%s/%s" event lastname firstname) "Download") ^
    HTML.div ~style:"display: flex; flex-wrap: wrap; gap: 10px;"
      (
        files
        |> List.sort compare
        |> List.map (fun f -> HTML.div (HTML.a ~target:"_blank" ("/admin/screenshot/"^event^"/"^f) (HTML.img ~width:"300" ("/admin/screenshot/"^event^"/"^f) ^ HTML.br () ^ f)))
        |> String.concat "\n"
      )
  in
  let head = {|<meta http-equiv="refresh" content="60">|} in
  let body = HTML.html ~head screenshots in
  Dream.html body

(** Latest screenshot from a student. The image is only sent if it has changed
    since the last request of the browser. *)
let latest_screenshot request =
  let event = Dream.param request "event" in
  let lastname = Dream.param request "lastname" in
  let firstname = Dream.param request "firstname" in
  let student = Student.make ~firstname ~lastname in
  match if Event.exists event then Event.student_latest_screenshot event student else None with
  | Some file when Sys.file_exists file ->
     let modified = Time.to_http (Unix.stat file).st_mtime in
     let headers = ["Last-Modified", modified; "Cache-Control", "no-cache"] in
     if Dream.header request "If-Modified-Since" = Some modified then Dream.empty ~headers `Not_Modified
     else
       let%lwt response = Dream.from_filesystem (Filename.dirname file) (Filename.basename file) request in
       List.iter (fun (name, value) -> Dream.set_header response name value) headers;
       Lwt.return response
  | _ -> Dream.respond ~status:`Not_Found "No screenshot found."

(** Page showing the latest screenshot from a student, see static/live.js. *)
let live request =
  let event = Dream.param request "event" in
  let lastname = Dream.param request "lastname" in
  let firstname = Dream.param request "firstname" in
  List.iter check_string [event; lastname; firstname];
  let body =
    HTML.h1 (Printf.sprintf "Latest screenshot from %s %s (%s)" firstname lastname event)
    ^ Printf.sprintf
{|<a id="link" target="_blank" href="/admin/screenshot/%s/%s/%s/latest"><img id="screenshot" width="100%%"></a>
<p id="caption"></p>
<script src="/live.js"></script>|}
      event lastname firstname
  in
  Dream.html @@ HTML.html body

(** Load a static file, if it is currently available. *)
let static_loader root path request =
  (* A null byte would truncate the name when opening the file, and thus bypass the restrictions. *)
  if String.contains path '\000' then Dream.empty `Not_Found
  else if Config.static_available (Unix.time ()) path then Dream.from_filesystem root path request
  else Dream.respond ~status:`Forbidden "This file is not available at this time."

let () =
  let test = ref false in
  let admin_password = ref None in
  let configs = ref [] in
  Arg.parse
    (Arg.align
       [
         "--admin-password", Arg.String (fun s -> admin_password := Some s), " Admin password.";
         "--config", Arg.String (fun s -> configs := s :: !configs), "file Additional configuration file, loaded after ssr.yml from the data directory.";
         "--data", Arg.Set_string Config.data, "dir Directory where data is stored (default: data).";
         "--test", Arg.Set test, " Only run tests.";
       ]
    )
    (fun _ -> ())
    "ssr [options]";
  (* Configuration files are loaded once all the arguments are parsed, since the data directory can be changed. *)
  List.iter Config.load (Filename.concat !Config.data "ssr.yml" :: List.rev !configs);
  Option.iter (fun s -> Config.admin_password := s) !admin_password;

  let basic_auth ~user ~password handler request =
    let expected = "Basic " ^ Base64.encode_string (user ^ ":" ^ password) in
    if Dream.header request "Authorization" = Some expected then handler request
    else Dream.respond ~status:`Unauthorized ~headers:["WWW-Authenticate", "Basic realm=\"SSR\""] "Authentication required"
  in
  let ensure_static handler request =
    match !Config.static_password with
    | Some password -> basic_auth ~user:!Config.static_user ~password handler request
    | None -> handler request
  in
  let ensure_admin handler request =
    basic_auth ~user:!Config.admin_user ~password:!Config.admin_password handler request
  in

  if not !test then
    Dream.run ~interface:"0.0.0.0"
    @@ Dream.logger
    @@ Dream.router
         [
           Dream.get "/" @@ (fun _ -> Dream.text "Hi SSR people!");
           Dream.get "/ssr.js" @@ Dream.from_filesystem "static" "ssr.js";
           Dream.get "/ssr.css" @@ Dream.from_filesystem "static" "ssr.css";
           Dream.get "/video.js" @@ Dream.from_filesystem "static" "video.js";
           Dream.get "/live.js" @@ Dream.from_filesystem "static" "live.js";
           Dream.post "/upload" upload;
           Dream.scope "/static" [ensure_static] [
             Dream.get "/**" @@ Dream.static ~loader:static_loader (Config.static ());
           ];
           Dream.scope "/admin" [ensure_admin] [
             Dream.get "/" admin;
             Dream.get "/screenshot/:event/:lastname/:firstname" live;
             Dream.get "/screenshot/:event/:lastname/:firstname/latest" latest_screenshot;
             Dream.get "/screenshot/**" @@ Dream.static (Config.events ());
             Dream.get "/screenshots/" all_screenshots;
             Dream.get "/screenshots/:event/:lastname/:firstname" screenshots;
             Dream.get "/video/:event/:lastname/:firstname" @@ video;
             Dream.get "/video/:event/:lastname/:firstname/stream" @@ video_stream;
             Dream.get "/zip/:event/:lastname/:firstname" @@ zip;
             Dream.get "/test/" @@ Dream.from_filesystem "static" "test.html";
           ];
         ]
