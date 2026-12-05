let usage () =
  Printf.eprintf
    "Usage:\n  %s server <port>\n  %s client <server-ip> <port> <client-id>\n"
    Sys.argv.(0) Sys.argv.(0);
  exit 2

let parse_port value =
  match int_of_string_opt value with
  | Some port when port >= 1 && port <= 65535 -> port
  | _ ->
      Printf.eprintf "Invalid port %S: expected an integer from 1 to 65535\n"
        value;
      exit 2

type client_role =
  | Professor
  | Student of State.student_id

let run_game_server port =
  let game_state = ref (Gameloop.create State.default_config) in

  (*Roles persist across disconnects so reconnecting clients keep their role.*)
  let client_roles = Hashtbl.create 8 in
  let professor_assigned = ref false in
  (*only the active connections*)
  let connected_clients = Hashtbl.create 8 in
  let next_player_id = ref 0 in
  Networker.Server.start_server_background port;
  let assign_role client_id =
    match Hashtbl.find_opt client_roles client_id with
    (*Handle a reconnecting client.*)
    | Some role -> Some role
    (*No new connections when the game is finished*)
    | None when State.phase (Gameloop.state !game_state) = State.Finished ->
        None
    | None when not !professor_assigned ->
        professor_assigned := true;
        Hashtbl.add client_roles client_id Professor;
        Some Professor
    (*Normal student joining*)
    | None ->
        incr next_player_id;
        let name = Printf.sprintf "P%d" !next_player_id in
        game_state := Gameloop.join !next_player_id ~name !game_state;
        let role = Student !next_player_id in
        Hashtbl.add client_roles client_id role;
        Some role
  in
  let handle_event event =
    match event with
    | Networker.Server.Client_connected client_id ->
        (*replace is just add if it doesn't already exist*)
        Hashtbl.replace connected_clients client_id ();
        ignore (assign_role client_id)
    (*handle a disconnecting player*)
    | Networker.Server.Client_disconnected client_id -> (
        Hashtbl.remove connected_clients client_id;
        match Hashtbl.find_opt client_roles client_id with
        | Some (Student id) ->
            game_state := Gameloop.handle (Gameloop.Disconnect id) !game_state
        | Some Professor | None -> ())
    (*Handle client messages like inputs*)
    | Networker.Server.Client_message (client_id, message) -> (
        match
          ( Hashtbl.find_opt client_roles client_id,
            Input_message.of_string message )
        with
        | Some (Student id), Some (Input_message.Key_down key) ->
            game_state :=
              Gameloop.handle (Gameloop.Key_down (id, key)) !game_state
        | Some (Student id), Some (Input_message.Key_up key) ->
            game_state :=
              Gameloop.handle (Gameloop.Key_up (id, key)) !game_state
        | Some Professor, Some Input_message.Start_game ->
            game_state := Gameloop.start !game_state
        | Some Professor, Some Input_message.Launch_assignments ->
            game_state :=
              Gameloop.handle
                (Gameloop.Launch Pattern.Assignments)
                !game_state
        | ( Some (Student _),
            Some (Input_message.Start_game | Input_message.Launch_assignments) )
        | ( Some Professor,
            Some (Input_message.Key_down _ | Input_message.Key_up _) ) ->
            Printf.eprintf "Ignoring input not allowed for client %s\n%!"
              client_id
        | _, None ->
            Printf.eprintf "Ignoring invalid input from client %s\n%!" client_id
        | None, Some _ ->
            Printf.eprintf "Ignoring input from unregistered client %s\n%!"
              client_id)
  in

  (*Main game and connection loop. TODO: these should be separated so messaging
    clients can't block the main game update. *)
  while true do
    List.iter handle_event (Networker.Server.take_events ());
    (*in the future game_state updates should be moved to gameloop so that
      game_loop calls tick. This is because the server thread should be
      asynchronous with game logic. *)
    game_state := Gameloop.tick !game_state;

    (*TODO: restructure clients getting their own snapshots*)
    let snapshots = Gameloop.snapshots !game_state in
    Hashtbl.iter
      (fun client_id () ->
        let snapshot =
          match Hashtbl.find_opt client_roles client_id with
          | Some Professor -> List.assoc_opt None snapshots
          | Some (Student id) -> List.assoc_opt (Some id) snapshots
          | None -> None
        in
        let snapshot =
          match snapshot with
          | Some snapshot -> snapshot
          | None -> Snapshot.of_state ~viewer:None (Gameloop.state !game_state)
        in
        ignore
          (*this should be changed to only follow custom_networker.ml*)
          (Networker.Server.send_to_client_if_connected client_id
             (Snapshot.to_string snapshot)))
      connected_clients;
    Unix.sleepf (1. /. 30.)
  done

let () =
  match Array.length Sys.argv with
  | 3 when Sys.argv.(1) = "server" -> run_game_server (parse_port Sys.argv.(2))
  (*this is for running a client via the CLI which is deprecated as of MS2*)
  | 5 when Sys.argv.(1) = "client" ->
      Networker.Client.start_client Sys.argv.(2)
        (parse_port Sys.argv.(3))
        Sys.argv.(4)
  | _ -> usage ()
