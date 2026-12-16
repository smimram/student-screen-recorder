(** Configuration. *)

open Extlib

let admin_user = ref "admin"
let admin_password = ref "admin"
let static_user = ref ""
let static_password = ref None

(** Options for static files. *)
type file_options =
  {
    after : float option; (** only available from this time *)
    before : float option; (** only available until this time *)
  }

(** Static files with restricted availability (paths are relative to the static directory). *)
let static_files : (string * file_options) list ref = ref []

(** Whether a static file is available at given time. *)
let static_available time file =
  match List.assoc_opt file !static_files with
  | Some a ->
     Option.fold ~none:true ~some:(fun t -> t <= time) a.after
     && Option.fold ~none:true ~some:(fun t -> time < t) a.before
  | None -> true

(** Parse the availability of a static file. In case of error the file is never
    available, so that a typo does not reveal it. *)
let availability file yaml =
  try
    let l = match yaml with `O l -> l | _ -> failwith "expected after / before" in
    List.fold_left
      (fun a -> function
        | "after", `String s -> { a with after = Some (Time.of_string s) }
        | "before", `String s -> { a with before = Some (Time.of_string s) }
        | k, _ -> failwith "invalid field %s" k
      ) { after = None; before = None } l
  with
  | e ->
     Dream.error (fun log -> log "Invalid availability for static file %s, it will not be served: %s" file (Printexc.to_string e));
     { after = Some infinity; before = None }

(** Path where all internal data is stored. *)
let data = ref "data"

(** Path where static files are stored. *)
let static () = Filename.concat !data "static"

(** Path where screenshots for events are stored. *)
let events () = Filename.concat !data "events"

(** Load the configuration file. *)
let load fname =
  Dream.log "Loading configuration file %s" fname;
  try
    let yaml = File.read fname |> Yaml.of_string |> Result.get_ok in
    let assoc_assoc l x = match List.assoc_opt x l with Some (`O l) -> l | _ -> [] in
    let on_string l (x:string) (f:string -> unit) = match List.assoc_opt x l with Some (`String s) -> f s | _ -> () in
    (
      match yaml with
      | `O l ->
        let admin = assoc_assoc l "admin" in
        on_string admin "username" (fun s -> Dream.log "Setting admin user to %s" s; admin_user := s);
        on_string admin "password" (fun s -> Dream.log "Setting admin password"; admin_password := s);
        let static = assoc_assoc l "static" in
        on_string static "username" (fun s -> Dream.log "Setting static user to %s" s; static_user := s);
        on_string static "password" (fun s -> Dream.log "Setting static password"; static_password := Some s);
        (
          match List.assoc_opt "files" static with
          | Some (`O files) ->
             List.iter
               (fun (file, yaml) ->
                 Dream.log "Restricting availability of static file %s" file;
                 static_files := (file, availability file yaml) :: List.remove_assoc file !static_files
               ) files
          | Some _ -> Dream.error (fun log -> log "Invalid static files: expected file names followed by after / before")
          | None -> ()
        )
      | `Null -> ()
      | _ -> assert false
    );
    Dream.log "Configuration loaded"
  with
  | e -> Dream.log "Could not load configuration: %s" @@ Printexc.to_string e
