open! Core
open Store

type log_state = Active | Inactive

type t = {
    id: Store.task_id;
    log_state : log_state;
    start_time : Time_float.t;
    end_time : Int64.t option;
  }

type log_type =
  | Start
  | End

let log_type_to_string = function
  | Start -> "START"
  | End -> "END"


let log_type_of_string = function
  | "START" -> Some Start
  | "END" -> Some End
  | _ -> None


type log =
  { log_type : log_type
  ; id : Store.task_id
  ; time : Time_float.t
  }

(*data storage*)
let serialize { log_type; id; time } =
  sprintf "%lX,TIME,%s,%s" id (log_type_to_string log_type) (Time_float.to_string time)

let de_serialize objs = ()

(*Creation*)
let start_timer id =
  if not (Store.is_valid_id @@ Int32.of_string id) then
    eprintf "%s is not a valid id\n%!" id
  else
    let time_log = {log_type=Start; id= Int32.of_string id; time= (Time_float.now ())} in
    Store.write_to_file @@ serialize time_log



let end_timer () = ()
let log_time log_time = ()

(*View funtions*)
let get_task_log id = ()
let get_tag_log tag = ()
