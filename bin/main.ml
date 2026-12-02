open! Core

type state = Todo | In_progress | Done
type task_id = int64

type task = {
    id: int;
    summary: string;
    prio: string;
    time_stamps: string list;
  }

type action =
  | Create of {
     id: task_id;
      summary: string;
    }
  | Add of {
      id: task_id;
      summary: string option;
      prio: string option;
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

let serialize =
  let current_time = Time_float.to_string_utc @@ Time_float.now () in
  function
    | Create { id; summary } -> write_to_file @@ Printf.sprintf "CREATE,%LX,SUMMARY,%s,%s" id summary current_time
    | Add {id; prio=Some prio; summary=None ;} -> write_to_file @@ Printf.sprintf "ADD,%LX,PRIO,%s,%s" id prio current_time
    | Add {id; prio=None; summary=Some summary} -> write_to_file @@ Printf.sprintf "ADD,%LX,SUMMARY,%s,%s" id summary  current_time
    | LogTime {id; timestamp} -> write_to_file "Not yet impl"
    | _ -> ()

let get_new_id () =
  Random.bits64 ()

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
             List.iter ~f:(fun (x, y) ->
                 match x with
                     | "-p" -> serialize (Add {id=id; summary=None; prio=Some y;})
                     | _ -> ()
               ) modif



let update args = ()
let list args = ()
let remove args = ()

let run = function
  | "add" :: tail -> add tail
  | "update" :: tail -> ()
  | "list" :: tail -> ()
  | "remove" :: tail -> ()
  | _ -> Printf.printf("Wrong arguments supplied\n")

let () =
  Random.self_init ();
  run (List.drop (Array.to_list @@ Sys.get_argv ()) 1);
