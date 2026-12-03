open! Core

type state = Todo | In_progress | On_hold | Done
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

type task_id = Int32.t

type task = {
    id: task_id;
    summary: string;
    prio: int option;
    state: string option;
  }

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
            Map.set acc ~key:id ~data:{ id; summary; prio=None; state=None}
         | [id; "ADD"; "PRIO"; prio; _] ->
            let id = task_id_of_hex id in
            Map.change acc id ~f:( Option.map ~f:(fun t -> {t with prio = Some (Int.of_string prio) }))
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
    | summary, prio when (String.mem summary ',') -> eprintf "Summary contains a comma which is unsupported"
    | summary, prio ->
       let id = get_new_id () in
       serialize (Create {id = id; summary = summary});
       serialize (Set {id = id;change = State Todo});
       Option.iter prio ~f:(fun p -> serialize (Set {id=id; change = Prio p}))

let is_valid_id = fun id ->
  Map.mem (get_state ()) id

let update id cmd value =
  if not @@ Map.mem (get_state()) (Int32.of_string id) then
    eprintf "No task with id %s" id else
    (match cmd with
     | "state" ->
        (match state_of_string value with
         | Some s -> serialize (Set{id=Int32.of_string id; change=State s})
         | None -> eprintf "%s is not a valid state" value)
     | "prio" ->
        (match value with
         | s -> serialize (Set{id=Int32.of_string id; change=Prio s}))
     | _ -> eprintf "Unknown command %s" cmd)

let ansi_encode_prio = fun x ->
match x with
  | n when n <= 30             -> x |> sprintf "\027[1;30;44m[%d]\027[0m"
  | n when n >  30 && n <= 60  -> x |> sprintf "\027[1;30;43m[%d]\027[0m"
  | n when n >  60 && n <= 90  -> x |> sprintf "\027[1;30;48;5;208m[%d]\027[0m"
  | n when n >  90             -> x |> sprintf "\027[1;30;41m[%d]\027[0m"
  | _ -> eprintf "Invalid prio %d" x; sprintf "[--]"

let list () =
  Map.to_alist (get_state ())
  |> List.sort ~compare:(fun (_,a) (_,b) -> Int.compare (Option.value a.prio ~default:00) (Option.value b.prio ~default:00))
  |> List.rev
  |> List.iter ~f:( fun (_, x) ->
      printf "[%lx] %s [%s] %s\n" x.id
        (ansi_encode_prio (Option.value x.prio ~default:00 ))
        (Option.value x.state ~default:"None")
        x.summary
    )

let run = function
  | "add" :: tail -> add tail;
  | "update" :: id :: cmd :: value :: _ -> update id cmd value; list ()
  | "list" :: _ -> list ()
  | "init" :: _ -> Out_channel.with_file app_data_file ~append:true ~f:ignore
  | _ -> Printf.printf("Wrong arguments supplied\n")

let () =
  Random.self_init ();
  run (List.drop (Array.to_list @@ Sys.get_argv ()) 1);
