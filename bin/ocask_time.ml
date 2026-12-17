open! Core
open Store

type log_state = Active | Inactive

type t = {
    id: Store.task_id;
    log_state : log_state;
    start_time : Time_float.t;
    end_time : Int64.t option;
  }

(*data storage*)
let serialize time: t -> string = ()


let de_serialize objs = ()

(*Creation*)
let start_timer id =
  if not (Store.is_valid_id @@ Int32.of_string id) then
    eprintf "%s is not a valid id\n%!" id
  else
    let time_log = {id= Int32.of_string id; log_state= Active; start_time= (Time_float.now ()); end_time= None} in
    Store.write_to_file @@ serialize time_log



let end_timer () = ()
let log_time log_time = ()

(*View funtions*)
let get_task_log id = ()
let get_tag_log tag = ()
