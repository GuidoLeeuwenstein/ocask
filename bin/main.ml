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
    tag: string option;
  }

type change =
  |Summary of string
  |Prio of string
  |State of state
  |Tag of string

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

let add args =
  let rec parse words prio tag = function
    | "-p" :: p :: rest when Option.is_some (Int.of_string_opt p) -> parse words (Some p) tag rest
    | "-t" :: t :: rest -> parse words prio (Some t) rest
    | word :: rest -> parse (word :: words) prio tag rest
    | [] -> String.concat ~sep:" " (List.rev words), prio, tag
    in
    match parse [] None None args  with
    | "", _ , _ -> eprintf "Add needs some words for the summary\n%!"
    | summary, prio, tag when (String.mem summary ',') -> eprintf "Summary contains a comma which is unsupported\n%!"
    | summary, prio, tag ->
       let id = get_new_id () in
       serialize (Create {id = id; summary = summary});
       serialize (Set {id = id;change = State Todo});
       Option.iter prio ~f:(fun p -> serialize (Set {id=id; change = Prio p}));
       Option.iter tag ~f:(fun t -> serialize (Set {id=id; change = Tag t}))

let is_valid_id = fun id ->
  Map.mem (get_state ()) id

let update id cmd value =
  if not @@ Map.mem (get_state()) (Int32.of_string id) then
    eprintf "No task with id %s\n%!" id else
    (match cmd with
     | "state" ->
        (match state_of_string value with
         | Some s -> serialize (Set{id=Int32.of_string id; change=State s})
         | None -> eprintf "%s is not a valid state\n%!" value)
     | "prio" ->
        (match value with
         | n when Option.is_some (Int.of_string_opt n) ->
               serialize (Set{id=Int32.of_string id; change=Prio n})
         | _ -> eprintf "Expected to be of type int: %s\n%!" value)
     | "tag" -> serialize (Set{id=Int32.of_string id; change=Tag value})
     | _ -> eprintf "Unknown command %s\n%!" cmd)

let ansi_encode_prio = fun x ->
match x with
  | n when n <= 30             -> x |> sprintf "\027[1;30;44m[%d]\027[0m"
  | n when n >  30 && n <= 60  -> x |> sprintf "\027[1;30;43m[%d]\027[0m"
  | n when n >  60 && n <= 90  -> x |> sprintf "\027[1;30;48;5;208m[%d]\027[0m"
  | n when n >  90             -> x |> sprintf "\027[1;30;41m[%d]\027[0m"
  | _ -> eprintf "Invalid prio %d\n%!" x; sprintf "[--]"

let list = function
  | [] ->
     Map.to_alist (get_state ())
     |> List.filter ~f:(fun (_,x) -> not (Option.equal String.equal x.state (Some (string_of_state Done))))
     |> List.sort ~compare:(fun (_,a) (_,b) -> Int.compare (Option.value a.prio ~default:00) (Option.value b.prio ~default:00))
     |> List.rev
     |> List.iter ~f:( fun (_, x) ->
                       printf "[%lx] %s [%s] %s [%s]\n" x.id
                         (ansi_encode_prio (Option.value x.prio ~default:00 ))
                         (Option.value x.state ~default:"None")
                         x.summary
                         (Option.value x.tag ~default:"None"))
  | x ->
     let rec filter inp qr =
       match inp with
       | [] -> List.rev qr
       | "-t" :: tag   :: rest -> filter rest ((fun x -> Option.equal String.equal x.tag (Some tag)) :: qr)
       | "-s" :: state :: rest -> filter rest ((fun x -> Option.equal String.equal x.state (Some state)) :: qr)
       | "-p" :: prio  :: rest ->
          (match int_of_string_opt prio with
           | Some p -> filter rest ((fun x -> (Option.value x.prio ~default:0) >= p) :: qr)
           | None -> eprintf "Prio NaN: %s\n%!" prio; filter rest qr)
       | x :: rest -> eprintf "Badly formatted qury %s \n%!" x; filter rest qr
     in
     let qr = filter x [] in
     Map.to_alist (get_state ())
     |> List.filter ~f:(fun (_,x) -> (List.exists qr ~f:(fun predicate -> predicate x )))
     |> List.sort ~compare:(fun (_,a) (_,b) -> Int.compare (Option.value a.prio ~default:00) (Option.value b.prio ~default:00))
     |> List.rev
     |> List.iter ~f:( fun (_, x) ->
                       printf "[%lx] %s [%s] %s [%s]\n" x.id
                         (ansi_encode_prio (Option.value x.prio ~default:00 ))
                         (Option.value x.state ~default:"None")
                         x.summary
                         (Option.value x.tag ~default:"None"))


let run = function
  | "add" :: tail -> add tail; list []
  | "update" :: id :: cmd :: value :: _ -> update id cmd value; list []
  | "done" :: id :: _ -> update id "state" "Done"; list []
  | "start" :: id :: _ -> update id "state" "In_progress"; list []
  | "list" :: tail -> list tail
  | "init" :: _ -> Out_channel.with_file app_data_file ~append:true ~f:ignore
  | _ -> Printf.printf("Wrong arguments supplied\n")

let () =
  Random.self_init ();
  run (List.drop (Array.to_list @@ Sys.get_argv ()) 1);
