let write_to_file obj =
  ()

let add = function
  | [] -> Printf.printf("Add can only be used in conjuction with some text\n")
  | args -> let rec aux (text, modif) = function
              | x :: tail when String.starts_with ~prefix: "-" x -> aux (text, x::modif) tail
              | x :: tail -> aux (x::text, modif) tail
              | [] -> (text, modif)
            in
            let (text, modif) = aux ([], []) args in
            let create_task = write_to_file (text, modif)
            in create_task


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
