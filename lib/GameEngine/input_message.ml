(*these are used for encoding client pressed to the server and decoding*)

type t =
  | Key_down of Gameloop.key
  | Key_up of Gameloop.key
  | Start_game
  | Launch of Pattern.id

let key_to_string = function
  | Gameloop.Up -> "ArrowUp"
  | Gameloop.Down -> "ArrowDown"
  | Gameloop.Left -> "ArrowLeft"
  | Gameloop.Right -> "ArrowRight"

let to_string = function
  | Key_down key -> "KEY_DOWN:" ^ key_to_string key
  | Key_up key -> "KEY_UP:" ^ key_to_string key
  | Start_game -> "START:GAME"
  | Launch a -> "LAUNCH:" ^ string_of_int (Pattern.key a)

let of_string message =
  match String.split_on_char ':' message with
  | [ "KEY_DOWN"; key_name ] ->
      Option.map (fun key -> Key_down key) (Gameloop.key_of_string key_name)
  | [ "KEY_UP"; key_name ] ->
      Option.map (fun key -> Key_up key) (Gameloop.key_of_string key_name)
  | [ "START"; "GAME" ] -> Some Start_game
  | [ "LAUNCH"; n ] -> (
      match int_of_string_opt n with
      | Some n -> Option.map (fun a -> Launch a) (Pattern.of_key n)
      | None -> None)
  | _ -> None
