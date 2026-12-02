open! Core

type state = Todo | In_progress | On_hold | Done [@@deriving sexp]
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

type task_id = Int32.t [@@deriving sexp]

type task = {
    id: task_id;
    summary: string;
    prio: string option;
    state: string option;
  }
              [@@deriving sexp]

type change =
  |Summary of string
  |Prio of string
  |State of state

type action =
  | Create of {
     id: task_id;
      summary: string;
    }
  | Set of {
      id: task_id;
      change: change;
    }

let write_to_file obj =
  let c = Out_channel.create  ~append:true ~perm:0o600 "tmp" in
   Out_channel.output_string c obj;
   Out_channel.output_char c '\n';
   Out_channel.close c

let task_id_of_hex (s : string) : task_id = Int32.of_string ("0x" ^ s)

let get_state () =
  let c = In_channel.create "tmp" in
  In_channel.input_lines c
  |> List.fold ~init:Int32.Map.empty ~f:(fun acc line ->
         match String.split line ~on:',' with
         | [id; "CREATE"; "SUMMARY"; summary; _ ] ->
            let id = task_id_of_hex id in
            Map.set acc ~key:id ~data:{ id; summary; prio=None; state=None}
         | [id; "ADD"; "PRIO"; prio; _] ->
            let id = task_id_of_hex id in
            Map.change acc id ~f:( Option.map ~f:(fun t -> {t with prio = Some prio }))
         | [id; "ADD"; "SUMMARY"; summary; _] ->
            let id = task_id_of_hex id in
            Map.change acc id ~f:( Option.map ~f:(fun t -> {t with summary = summary}))
         | [id; "ADD"; "STATE"; state; _] ->
            let id = task_id_of_hex id in
            Map.change acc id ~f:( Option.map ~f:(fun t -> {t with state = Some state}))
         | _ -> acc
                                         )
let encode_change = function
  | Summary s -> "SUMMARY", s
  | Prio p -> "PRIO", p
  | State s -> "STATE", string_of_state s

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

let add args =
  let rec parse words prio = function
    | "-p" :: p :: rest -> parse words (Some p) rest
    | word :: rest -> parse (word :: words) prio rest
    | [] -> String.concat ~sep:" " (List.rev words), prio
    in
    match parse [] None args with
    | "", _ -> eprintf "Add needs some words for the summary"
    | summary, prio when (String.mem summary 's') -> eprintf "Summary contains a comma which is unsupported"
    | summary, prio ->
       let id = get_new_id () in
       serialize (Create {id = id; summary = summary});
       serialize (Set {id = id;change = State Todo});
       Option.iter prio ~f:(fun p -> serialize (Set {id=id; change = Prio p}))

let is_valid_id = fun id ->
  Map.mem (get_state ()) id

let update = function
  | [] -> Printf.printf("Update can only be called with an action and an id")
  | id :: cmd :: value :: _ ->
     if not @@ Map.mem (get_state()) (Int32.of_string id) then
       eprintf "No task with id %s" id else
       (match cmd with
       | "state" ->
          (match state_of_string value with
          | Some s -> serialize (Set{id=Int32.of_string id; change=State s})
          | None -> eprintf "%s is not a valid state" value)
       | _ -> eprintf "Unknown command %s" cmd)
  | _ -> eprintf "Unknown unknown format"


let list () =
  get_state ()
  |> [%sexp_of: task Int32.Map.t]
  |> Sexp.to_string_hum
  |> print_endline

let run = function
  | "add" :: tail -> add tail
  | "update" :: tail -> update tail
  | "list" :: _ -> list ()
  | _ -> Printf.printf("Wrong arguments supplied\n")

let () =
  Random.self_init ();
  run (List.drop (Array.to_list @@ Sys.get_argv ()) 1);
