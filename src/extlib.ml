let failwith fmt = Printf.ksprintf failwith fmt

module Dream = struct
  include Dream

  let text s =
    Dream.respond ~headers:["Content-Type", "text/plain; charset=utf-8"] s
end

module List = struct
  include List

  let diff l1 l2 =
    List.filter (fun x -> not (List.mem x l2)) l1

  let filter_map_pairs f l =
    let rec aux = function
      | x::l -> (List.filter_map (f x) l)@(aux l)
      | [] -> []
    in
    aux l

  let assoc_all k l =
    List.filter_map (fun (k',v) -> if k = k' then Some v else None) l

  (** Convert an association list to a list of associations (key / values). *)
  let assocs l =
    let keys = List.map fst l |> List.sort_uniq Stdlib.compare in
    List.map (fun k -> k, assoc_all k l) keys
end

module File = struct
  let read fname =
    let ic = open_in fname in
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic;
    s

  let write fname s =
    let oc = open_out fname in
    output_string oc s;
    close_out oc
end

module PNG = struct
  (** Width and height of a PNG file, if it is one. *)
  let size fname =
    In_channel.with_open_bin fname
      (fun ic ->
        match In_channel.really_input_string ic 24 with
        | Some s when String.starts_with ~prefix:"\x89PNG\r\n\x1a\n" s ->
           let get i = Int32.to_int (String.get_int32_be s i) in
           Some (get 16, get 20)
        | _ -> None)
end

(** Disk usage. *)
module Disk = struct
  (** Sizes are in bytes. *)
  type t =
    {
      total : float;
      used : float; (** used by the path itself, not by the whole partition *)
      available : float;
    }

  (** Size of the contents of a directory. *)
  let size path =
    let ic = Unix.open_process_args_in "du" [|"du"; "-s"; "-k"; "-H"; path|] in
    let s = In_channel.input_all ic in
    (* We ignore the exit status: du still prints the total when some files are not readable. *)
    ignore (Unix.close_process_in ic);
    Scanf.sscanf s "%f" (fun s -> s *. 1024.)

  (** Size of given path, along with the available and total space on its partition. *)
  let usage path =
    try
      let ic = Unix.open_process_args_in "df" [|"df"; "-P"; "-k"; path|] in
      let lines = In_channel.input_all ic |> String.split_on_char '\n' in
      match Unix.close_process_in ic, lines with
      | Unix.WEXITED 0, _header::line::_ ->
         Scanf.sscanf line "%s %f %f %f"
           (fun _ total _ available ->
             Some { total = total *. 1024.; used = size path; available = available *. 1024. })
      | _ -> None
    with
    | e ->
       Dream.log "Could not determine disk usage: %s" (Printexc.to_string e);
       None

  (** String representation of a size. *)
  let string_of_size s =
    let rec aux s = function
      | [u] -> Printf.sprintf "%.1f %s" s u
      | u::uu -> if s < 1024. then Printf.sprintf "%.1f %s" s u else aux (s /. 1024.) uu
      | [] -> assert false
    in
    aux s ["B"; "KiB"; "MiB"; "GiB"; "TiB"]
end

(** CPU usage. *)
module CPU = struct
  (** Number of cores. *)
  let cores () = Domain.recommended_domain_count ()

  (** Load average over the last minute. *)
  let load () =
    try
      let line = In_channel.with_open_bin "/proc/loadavg" In_channel.input_all in
      Some (Scanf.sscanf line "%f" Fun.id)
    with
    | e ->
       Dream.log "Could not determine CPU load: %s" (Printexc.to_string e);
       None
end

module Time = struct
  (** Parse a local time of the form "2026-12-15T14:00" or "2026-12-15 14:00". *)
  let of_string s =
    let year, month, day, hour, min, sec =
      Scanf.sscanf s "%4u-%2u-%2u%c%2u:%2u%!"
        (fun y m d sep h mi ->
          if not (List.mem sep ['T'; ' '] && 1 <= m && m <= 12 && 1 <= d && d <= 31 && h <= 23 && mi <= 59) then failwith "Invalid time: %s" s;
          (y, m, d, h, mi, 0))
    in
    let tm =
      {
        Unix.
        tm_sec = sec;
        tm_min = min;
        tm_hour = hour;
        tm_mday = day;
        tm_mon = month - 1;
        tm_year = year - 1900;
        tm_wday = 0;
        tm_yday = 0;
        tm_isdst = false;
      }
    in
    fst @@ Unix.mktime tm

  (** Local time, in the format accepted by [of_string]. *)
  let to_string t =
    let open Unix in
    let tm = Unix.localtime t in
    Printf.sprintf "%04d-%02d-%02d %02d:%02d" (tm.tm_year+1900) (tm.tm_mon+1) tm.tm_mday tm.tm_hour tm.tm_min

  (** Time in the format of HTTP headers, such as "Thu, 17 Dec 2026 09:00:00 GMT". *)
  let to_http t =
    let open Unix in
    let tm = Unix.gmtime t in
    let day = [|"Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat"|].(tm.tm_wday) in
    let month = [|"Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec"|].(tm.tm_mon) in
    Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" day tm.tm_mday month (tm.tm_year+1900) tm.tm_hour tm.tm_min tm.tm_sec
end

module String = struct
  include String

  let space_to_dash s = String.init (String.length s) (fun i -> if s.[i] = ' ' then '-' else s.[i])

  (** Change the case of a unicode character. The standard library only handles
      ASCII, we also support accented latin letters (up to U+017F). *)
  let uchar_case ~upper u =
    let c = Uchar.to_int u in
    let within = List.exists (fun (a,b) -> a <= c && c <= b) in
    let c =
      (* Uppercase and lowercase are separated by 32. *)
      if upper && within [0x61,0x7a; 0xe0,0xf6; 0xf8,0xfe] then c - 32
      else if not upper && within [0x41,0x5a; 0xc0,0xd6; 0xd8,0xde] then c + 32
      else if upper && c = 0xff then 0x178
      else if not upper && c = 0x178 then 0xff
      (* Uppercase is even and lowercase is the next one. *)
      else if within [0x100,0x12f; 0x132,0x137; 0x14a,0x177] then if upper then c land (lnot 1) else c lor 1
      (* Uppercase is odd and lowercase is the next one. *)
      else if within [0x139,0x148; 0x179,0x17e] then if upper then c - 1 + c land 1 else c + c land 1
      else c
    in
    Uchar.of_int c

  (** Put the first letter of each word (separated by spaces or hyphens) in uppercase and
      the others in lowercase. The string is supposed to be encoded in UTF-8. *)
  let capitalize_words s =
    let b = Buffer.create (String.length s) in
    let rec aux upper i =
      if i < String.length s then
        let d = String.get_utf_8_uchar s i in
        let u = Uchar.utf_decode_uchar d in
        Buffer.add_utf_8_uchar b (uchar_case ~upper u);
        aux (s.[i] = ' ' || s.[i] = '-') (i + Uchar.utf_decode_length d)
    in
    aux true 0;
    Buffer.contents b
end

module Yaml = struct
  include Yaml

  module Util = struct
    include Util

    let to_string_option_exn = function
      | `String s -> Some s
      | `Null -> None
      | _ -> assert false

    let of_string_option = function
      | Some s -> `String s
      | None -> `Null
  end
end
