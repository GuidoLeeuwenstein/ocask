type task_id = int
type priority = int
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
  | Update of {
      id: task_id;
      summary: string option;
      prio: int option;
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

  let string_of_action = function
    | Create { id; summary } -> Printf.sprintf "CREATE,%d,SUMMARY,%s,%d" id summary (int_of_float (Unix.time ()))
    | Update {id} -> "Bla"
    | LogTime {id; timestamp} -> "Bla"

let add = function
  | [] -> Printf.printf("Add can only be used in conjuction with some text\n")
  | args -> let rec aux (text, modif) = function
              | x :: tail when String.starts_with ~prefix: "-" x -> aux (text, x::modif) tail
              | x :: tail -> aux (x::text, modif) tail
              | [] -> (List.rev text, List.rev modif)
            in
            let (text, modif) = aux ([], []) args in
            write_to_file (string_of_action (Create {
                id = 0;
                summary = String.concat " " text;
              }))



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
