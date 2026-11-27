type task_id = int
type priority = string
type state = Todo | In_progress | Done

type task = {
    id: task_id;
    summary: string;
    prio: priority;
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
      prio: priority option;
    }
  | LogTime of {
      id: task_id;
      timestamp: string;
    }

let write_to_file obj =
  let c = open_out_gen [Open_wronly; Open_append; Open_creat] 0o600 "tmp" in
   output_string c obj;
   output_char c '\n';
   Out_channel.close c

let serialize = function
    | Create { id; summary } -> write_to_file @@ Printf.sprintf "CREATE,%d,SUMMARY,%s,%d" id summary (int_of_float (Unix.time ()))
    | Add {id; prio=Some prio; summary=None ;} -> write_to_file @@ Printf.sprintf "ADD,%d,PRIO,%s,%d" id prio (int_of_float (Unix.time ()))
    | Add {id; prio=None; summary=Some summary} -> write_to_file @@ Printf.sprintf "ADD,%d,SUMMARY,%s,%d" id summary (int_of_float (Unix.time ()))
    | LogTime {id; timestamp} -> write_to_file "Not yet impl"
    | _ -> ()
let get_new_id () =
  0

let add = function
  | [] -> Printf.printf("Add can only be used in conjuction with some text\n")
  | args -> let rec aux (text, modif) = function
              | x :: y :: tail when String.starts_with ~prefix: "-" x -> aux (text, (x, y)::modif) tail
              | x :: tail -> aux (x::text, modif) tail
              | [] -> (List.rev text, List.rev modif)
            in
            let (text, modif) = aux ([], []) args in
            let id = get_new_id () in
             serialize (Create {
                id = id;
                summary = String.concat " " text;
               });
             List.iter (fun (x, y) ->
                 match x with
                     | "-p" -> serialize (Add {id=id; summary=None; prio=Some y;})
                     | "-s" -> serialize (Add {id=id; summary=Some y; prio=None;})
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
   run (List.tl @@ Array.to_list Sys.argv); 
