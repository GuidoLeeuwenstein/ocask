open! Core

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
     let id = Store.get_new_id () in
     Store.serialize (Create {id = id; summary = summary});
     Store.serialize (Set {id = id;change = State Todo});
     Option.iter prio ~f:(fun p -> Store.serialize (Set {id=id; change = Prio p}));
     Option.iter tag ~f:(fun t -> Store.serialize (Set {id=id; change = Tag t}))

let update id cmd value =
  if not @@ Map.mem (Store.get_state()) (Int32.of_string id) then
    eprintf "No task with id %s\n%!" id else
    (match cmd with
     | "state" ->
        (match Store.state_of_string value with
         | Some s -> Store.serialize (Set{id=Int32.of_string id; change=State s})
         | None -> eprintf "%s is not a valid state\n%!" value)
     | "prio" ->
        (match value with
         | n when Option.is_some (Int.of_string_opt n) ->
            Store.serialize (Set{id=Int32.of_string id; change=Prio n})
         | _ -> eprintf "Expected to be of type int: %s\n%!" value)
     | "tag" -> Store.serialize (Set{id=Int32.of_string id; change=Tag value})
     | _ -> eprintf "Unknown command %s\n%!" cmd)

let ansi_encode_prio = fun x ->
  match x with
  | n when n =  00             ->      sprintf "\027[1;30;44m[00]\027[0m"
  | n when n <= 30             -> x |> sprintf "\027[1;30;44m[%d]\027[0m"
  | n when n >  30 && n <= 60  -> x |> sprintf "\027[1;30;43m[%d]\027[0m"
  | n when n >  60 && n <= 90  -> x |> sprintf "\027[1;30;48;5;208m[%d]\027[0m"
  | n when n >  90             -> x |> sprintf "\027[1;30;41m[%d]\027[0m"
  | _ -> eprintf "Invalid prio %d\n%!" x; sprintf "[--]"

let list ?size inp =
  let rec aux inp qr =
    match inp with
    | [] -> List.rev qr
    | "-t" :: tag   :: rest -> aux rest ((fun (x : Store.t) -> Option.equal String.equal x.tag (Some tag)) :: qr)
    | "-s" :: state :: rest -> aux rest ((fun (x : Store.t) -> Option.equal String.equal x.state (Some state)) :: qr)
    | "-p" :: prio  :: rest ->
       (match int_of_string_opt prio with
        | Some p -> aux rest ((fun x -> (Option.value x.prio ~default:0) >= p) :: qr)
        | None -> eprintf "Prio NaN: %s\n%!" prio; aux rest qr)
    | x :: rest -> eprintf "Badly formatted qury %s \n%!" x; aux rest qr
  in
  let qr = aux inp [(fun x -> not @@ Option.equal String.equal x.state (Some "Done"))] in
  Map.to_alist (Store.get_state ())
  |> (if not @@ List.is_empty qr
      then List.filter ~f:(fun (_,x) -> (List.exists qr ~f:(fun predicate -> predicate x )))
      else Fun.id)
  |> List.sort ~compare:(fun (_,a) (_,b) -> Int.compare
                              (Option.value a.prio ~default:00)
                              (Option.value b.prio ~default:00))
  |> (fun l -> match size with | Some s -> List.take l s | None -> l)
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
  | "head" :: tail -> list ~size:5 tail
  | "init" :: _ -> Out_channel.with_file Store.app_data_file ~append:true ~f:ignore
  | _ -> Printf.printf("Wrong arguments supplied\n")

let () =
  Random.self_init ();
  run (List.drop (Array.to_list @@ Sys.get_argv ()) 1);
