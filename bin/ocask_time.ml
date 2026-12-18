open! Core
open Store

type t = {
    start_time : Int64.t;
    end_time : Int64.t;
  }

(*data storage*)
let serialise times = ()
let de_serialise objs = ()

(*Creation*)
let start_timer () = ()
let end_timer () = ()
let log_time log_time = ()

(*View funtions*)
let get_task_log id = ()

let get_tag_log tag = ()
