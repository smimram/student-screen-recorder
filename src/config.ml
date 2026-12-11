(** Configuration. *)

open Extlib

let admin_user = ref "admin"
let admin_password = ref "admin"
let static_user = ref ""
let static_password = ref None

(** Path where all internal data is stored. *)
let data = ref "data"

(** Path where static files are stored. *)
let static = ref "data/static"

(** Path where screenshots for events are stored. *)
let events = ref "data/events"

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
        on_string static "password" (fun s -> Dream.log "Setting static password"; static_password := Some s)
      | `Null -> ()
      | _ -> assert false
    );
    Dream.log "Configuration loaded"
  with
  | e -> Dream.log "Could not load configuration: %s" @@ Printexc.to_string e
