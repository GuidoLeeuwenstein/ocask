open! Core

type task_id = Int32.t
type state = Todo | In_progress | On_hold | Done
type t = {
    id: task_id;
    summary: string;
    prio: int option;
    state: string option;
    tag: string option;
  }

type change =
  |Summary of string
  |Prio of string
  |State of state
  |Tag of string

let state_of_string = function
  | "Todo" -> Some Todo
  | "In_progress" -> Some In_progress
  | "On_hold" -> Some On_hold
  | "Done" -> Some Done
  | _ -> None

let string_of_state = function
  |  Todo -> "Todo"
  |  In_progress -> "In_progress"
  |  On_hold -> "On_hold"
  |  Done -> "Done"

type action =
  | Create of {
      id: task_id;
      summary: string;
    }
  | Set of {
      id: task_id;
      change: change;
    }

let app_data_file: string =
  let xdg = Xdg.create ~env:Sys.getenv () in
  Filename.concat (Xdg.data_dir xdg) "ocask"

let write_to_file obj =
  let c = Out_channel.create ~append:true app_data_file in
  Out_channel.output_string c obj;
  Out_channel.output_char c '\n';
  Out_channel.close c

let task_id_of_hex (s : string) : task_id = Int32.of_string ("0x" ^ s)

let get_state () =
  In_channel.read_lines app_data_file
  |> List.fold ~init:Int32.Map.empty ~f:(fun acc line ->
         match String.split line ~on:',' with
         | [id; "CREATE"; "SUMMARY"; summary; _ ] ->
            let id = task_id_of_hex id in
            Map.set acc ~key:id ~data:{ id; summary; prio=None; state=None; tag=None}
         | [id; "ADD"; change; value; _] ->
            let id = task_id_of_hex id in
            (match change with
             | "PRIO" -> Map.change acc id ~f:( Option.map ~f:(fun t -> {t with prio = Some (Int.of_string value) }))
             | "SUMMARY" -> Map.change acc id ~f:( Option.map ~f:(fun t -> {t with summary = value}))
             | "STATE" -> Map.change acc id ~f:( Option.map ~f:(fun t -> {t with state = Some value}))
             | "TAG" -> Map.change acc id ~f:( Option.map ~f:(fun t -> {t with tag = Some value}))
             | _ -> eprintf "Unknown database change %s\n\n%!" change; acc )
         | _ -> acc
       )

let encode_change = function
  | Summary s -> "SUMMARY", s
  | Prio p -> "PRIO", p
  | State s -> "STATE", string_of_state s
  | Tag t -> "TAG", t


let serialize action =
  let current_time = Time_float.to_string_utc @@ Time_float.now () in
  let id, kind, (field, value) =
    match action with
    | Create { id; summary } -> id, "CREATE", ("SUMMARY", summary)
    | Set {id; change} -> id, "ADD", encode_change change
  in
  write_to_file @@ sprintf "%lX,%s,%s,%s,%s" id kind field value current_time


let get_new_id () =
  match Map.max_elt (get_state ()) with
  | Some (max_id, _) -> Int32.succ max_id
  | None -> 1l

let is_valid_id = fun id ->
  Map.mem (get_state ()) id

