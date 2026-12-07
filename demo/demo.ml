open Js_of_ocaml

let connection : Networker_browser.Browser_client.t option ref = ref None

(* Keyboard state (Artyom): the arrow keys this player holds, and their standing
   from the latest snapshot. Only real changes are sent; see
   lib/Client/input.mli. *)
let keys = ref Input.empty
let standing : State.standing option ref = ref None

let input_element id =
  Option.get (Dom_html.getElementById_coerce id Dom_html.CoerceTo.input)

let status_element = Dom_html.getElementById "connection-status"

let set_status message =
  status_element##.textContent := Js.Opt.return (Js.string message)

let status_to_string = function
  | Networker_browser.Browser_client.Connecting -> "Connecting..."
  | Networker_browser.Browser_client.Connected -> "Connected"
  | Networker_browser.Browser_client.Rejected
      "ID_REJECTED: client ID is already in use" ->
      "That client ID is already in use. Please choose a different ID."
  | Networker_browser.Browser_client.Rejected message -> "Rejected: " ^ message
  | Networker_browser.Browser_client.Disconnected -> "Disconnected"
  | Networker_browser.Browser_client.Error message ->
      "Connection error: " ^ message

let send_input input =
  match !connection with
  | Some client
    when Networker_browser.Browser_client.status client
         = Networker_browser.Browser_client.Connected -> (
      try
        Networker_browser.Browser_client.send client
          (Input_message.to_string input)
      with Invalid_argument error -> set_status error)
  | Some _ | None -> ()

let websocket_url () =
  let location = Dom_html.window##.location in
  let scheme =
    if Js.to_string location##.protocol = "https:" then "wss" else "ws"
  in
  Printf.sprintf "%s://%s:9001" scheme (Js.to_string location##.hostname)

let typing () =
  Js.Opt.case
    Dom_html.document##.activeElement
    (fun () -> false)
    (fun element ->
      match Js.Opt.to_option (Dom_html.CoerceTo.input element) with
      | Some _ -> true
      | None ->
          Option.is_some (Js.Opt.to_option (Dom_html.CoerceTo.textarea element)))

let rec show_snapshot snapshot =
  Rendering.Render.render snapshot;
  set_standing
    (Option.map
       (fun (student : State.student) -> student.State.standing)
       (Snapshot.me snapshot))

and set_standing new_standing =
  if new_standing <> !standing then begin
    if not (Input.can_move new_standing) then handle_key Input.Blur;
    standing := new_standing
  end

and handle_key event =
  if Input.can_move !standing then begin
    let keys', changes = Input.update event !keys in
    keys := keys';
    List.iter (fun change -> send_input (Input.to_message change)) changes
  end

let connect () =
  let client_id_input = input_element "client-id" in
  let client_id = Js.to_string client_id_input##.value in
  if client_id = "" then set_status "Enter a unique client ID."
  else (
    Option.iter Networker_browser.Browser_client.close !connection;
    keys := Input.empty;
    standing := None;
    try
      connection :=
        Some
          (Networker_browser.Browser_client.connect ~url:(websocket_url ())
             ~client_id
             ~on_status:(fun status -> set_status (status_to_string status))
             ~on_message:(fun message ->
               try show_snapshot (Snapshot.of_string message)
               with Failure error ->
                 set_status ("Invalid game snapshot: " ^ error)));
      set_status "Connecting..."
    with Invalid_argument error -> set_status error)

let key_of ev = Js.Optdef.case ev##.key (fun () -> "") Js.to_string

let launch_of_key ev =
  let from_key = Option.bind (int_of_string_opt (key_of ev)) Pattern.of_key in
  match from_key with
  | Some _ -> from_key
  | None ->
      let code = Js.Optdef.case ev##.code (fun () -> "") Js.to_string in
      let key =
        match code with
        | "Digit1" | "Numpad1" -> 1
        | "Digit2" | "Numpad2" -> 2
        | "Digit3" | "Numpad3" -> 3
        | "Digit4" | "Numpad4" -> 4
        | "Digit5" | "Numpad5" -> 5
        | _ -> 0
      in
      Pattern.of_key key

let () =
  let connect_button =
    Option.get
      (Dom_html.getElementById_coerce "connect-button" Dom_html.CoerceTo.button)
  in
  connect_button##.onclick :=
    Dom_html.handler (fun _ ->
        connect ();
        Js._false);
  Dom_html.document##.onkeydown
  := Dom_html.handler (fun ev ->
      if not (typing ()) then begin
        let k = key_of ev in
        match Gameloop.key_of_string k with
        | Some _ ->
            handle_key (Input.Key_down k);
            Dom.preventDefault ev
        | None ->
            if k = "Enter" then begin
              send_input Input_message.Start_game;
              Dom.preventDefault ev
            end
            else if k = " " then begin
              send_input (Input_message.Launch Pattern.Assignments);
              Dom.preventDefault ev
            end
            else
              match launch_of_key ev with
              | Some a ->
                  send_input (Input_message.Launch a);
                  Dom.preventDefault ev
              | None -> ()
      end;
      Js._true);
  Dom_html.document##.onkeyup
  := Dom_html.handler (fun ev ->
      if not (typing ()) then handle_key (Input.Key_up (key_of ev));
      Js._true);
  (* Switching tabs or windows hides the key releases from the page, so release
     every held key now. *)
  Dom_html.window##.onblur :=
    Dom_html.handler (fun _ ->
        handle_key Input.Blur;
        Js._true)
