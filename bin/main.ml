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
    time_stamps: string list;
  }
[@@deriving sexp]

type action =
  | Create of {
     id: task_id;
      summary: string;
    }
  | Add of {
      id: task_id;
      summary: string option;
      prio: string option;
      state: state option;
    }
  | LogTime of {
      id: task_id;
      timestamp: string;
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
            Map.set acc ~key:id ~data:{ id; summary; prio=None; state=None; time_stamps=[]}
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

let serialize =
  let current_time = Time_float.to_string_utc @@ Time_float.now () in
  function
    | Create { id; summary } -> write_to_file @@ Printf.sprintf "%lX,CREATE,SUMMARY,%s,%s" id summary current_time
    | Add {id; prio=Some prio; summary=None ;} -> write_to_file @@ Printf.sprintf "%lX,ADD,PRIO,%s,%s" id prio current_time
    | Add {id; prio=None; summary=Some summary} -> write_to_file @@ Printf.sprintf "%lX,ADD,SUMMARY,%s,%s" id summary current_time
    | Add {id; prio=None; summary=None; state=Some state} -> write_to_file @@ Printf.sprintf "%lX,ADD,STATE,%s,%s" id (string_of_state state) current_time
    | LogTime {id; timestamp} -> write_to_file "Not yet impl"
    | _ -> eprintf "not yett implemented"

let get_new_id () =
  match Map.max_elt (get_state ()) with
  | Some (max_id, _) -> Int32.succ max_id
  | None -> 1l

let add = function
  | [] -> Printf.printf("Add can only be used in conjuction with some text\n")
  | args -> let rec aux (text, modif) = function
              | x :: y :: tail when String.is_prefix ~prefix: "-" x -> aux (text, (x, y)::modif) tail
              | x :: tail -> aux (x::text, modif) tail
              | [] -> (List.rev text, List.rev modif)
            in
            let (text, modif) = aux ([], []) args in
            let id = get_new_id () in
             serialize (Create {
                id = id;
                summary = String.concat ~sep:" " text;
               });
             serialize (Add {
                            id = id;
                            prio=None;
                            summary=None;
                            state = Some Todo
               });
             List.iter ~f:(fun (x, y) ->
                 match x with
                     | "-p" -> serialize (Add {id=id; summary=None; prio=Some y; state=None})
                     | _ -> ()
               ) modif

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
          | Some s -> serialize (Add{id=Int32.of_string id; prio=None; summary=None; state=Some s})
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
