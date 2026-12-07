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

(* [cut_utf8 s n] is the longest start of [s] that has at most [n] bytes and
   does not end in the middle of a multi-byte character (such as an emoji). *)
let cut_utf8 s n =
  if String.length s <= n then s
  else
    (* Bytes 0b10xxxxxx continue the character before them. *)
    let rec back i =
      if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then back (i - 1) else i
    in
    String.sub s 0 (back n)

(* [student_name client_id number] is the name shown for a student: the client
   ID they typed, trimmed and cut to the round's name limit (16), or "P<number>"
   if nothing is left, so [State.add_student] always accepts it. *)
let student_name client_id number =
  let limit = State.default_config.max_name_len in
  let name = String.trim (cut_utf8 (String.trim client_id) limit) in
  if name = "" then Printf.sprintf "P%d" number else name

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
        let name = student_name client_id !next_player_id in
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
        | Some Professor, Some (Input_message.Launch a) ->
            game_state := Gameloop.handle (Gameloop.Launch a) !game_state
        | ( Some (Student _),
            Some (Input_message.Start_game | Input_message.Launch _) )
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
    let tick_start = Unix.gettimeofday () in
    List.iter handle_event (Networker.Server.take_events ());
    (*in the future game_state updates should be moved to gameloop so that
      game_loop calls tick. This is because the server thread should be
      asynchronous with game logic. *)
    game_state := Gameloop.tick !game_state;

    (*Every client sees the same round; only the viewer differs. So the round is
      written as JSON once per tick, and each client's viewer is added to it,
      instead of writing a whole snapshot for every client.*)
    let shared =
      Snapshot.share
        (Snapshot.of_state
           ~sched:(Gameloop.scheduler !game_state)
           ~viewer:None
           (Gameloop.state !game_state))
    in
    Hashtbl.iter
      (fun client_id () ->
        let viewer =
          match Hashtbl.find_opt client_roles client_id with
          | Some (Student id) -> Some id
          | Some Professor | None -> None
        in
        ignore
          (*this should be changed to only follow custom_networker.ml*)
          (Networker.Server.send_to_client_if_connected client_id
             (Snapshot.to_string_for viewer shared)))
      connected_clients;
    (*Sleep only for what is left of this tick's 1/30 s, so the work above does
      not slow the game down.*)
    let elapsed = Unix.gettimeofday () -. tick_start in
    if elapsed >= 0. && elapsed < 1. /. 30. then
      Unix.sleepf ((1. /. 30.) -. elapsed)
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
