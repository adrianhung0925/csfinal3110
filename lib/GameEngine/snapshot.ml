type button = {
  key : int;
  name : string;
  cost : float;
  cooldown : int;
  cooldown_left : int;
  uses_left : int option;
  locked : bool;
}
[@@deriving yojson]

type t = {
  viewer : State.student_id option;
  config : State.config;
  phase : State.phase;
  ticks_left : int;
  students : State.student list;
  bullets : State.bullet list;
  enrolled : int;
  kills : int;
  leaderboard : State.student list;
  energy : float;
  max_energy : float;
  cooldowns : (int * int) list;
  buttons : button list;
}
[@@deriving yojson]

(** [button sched ~quarter a] is the attack-bar button for [a]'s key: the attack
    that key launches now, or, once every attack on that key is used up, the
    last one (shown with [uses_left = Some 0]). It is [locked] if that attack is
    not allowed yet in quarter [quarter] of the semester. *)
let button sched ~quarter a =
  let k = Pattern.key a in
  let shown =
    match Scheduler.on_key k sched with
    | Some b -> b
    | None ->
        List.fold_left
          (fun last b -> if Pattern.key b = k then b else last)
          a Pattern.every
  in
  {
    key = k;
    name = Pattern.name shown;
    cost = Pattern.cost shown;
    cooldown = Pattern.cooldown shown;
    cooldown_left = Scheduler.cooldown_left shown sched;
    uses_left = Scheduler.uses_left shown sched;
    locked = quarter < Pattern.from_quarter shown;
  }

let of_state ?(sched = Scheduler.init Scheduler.default_config) ~viewer st =
  let quarter =
    Pattern.quarter (State.config st) ~ticks_left:(State.ticks_left st)
  in
  {
    viewer;
    config = State.config st;
    phase = State.phase st;
    ticks_left = State.ticks_left st;
    students = State.students st;
    bullets = State.bullets st;
    enrolled = State.enrolled_count st;
    kills = State.kills st;
    leaderboard =
      (if State.phase st = State.Finished then State.leaderboard st else []);
    energy = Scheduler.energy sched;
    max_energy = (Scheduler.config sched).max_energy;
    cooldowns =
      List.map
        (fun a ->
          let b = button sched ~quarter a in
          (b.key, b.cooldown_left))
        Pattern.all;
    buttons = List.map (button sched ~quarter) Pattern.all;
  }

let me snap =
  match snap.viewer with
  | None -> None
  | Some id ->
      List.find_opt (fun (s : State.student) -> s.id = id) snap.students

let to_string snap = Yojson.Safe.to_string (to_yojson snap)

(* The JSON of a snapshot is ["{\"viewer\":" ^ viewer ^ "," ^ rest], because
   [viewer] is the first field of [t]. [shared] is [rest]. *)
type shared = string

let viewer_json = function
  | None -> "null"
  | Some id -> string_of_int id

let share snap =
  let full = to_string { snap with viewer = None } in
  let prefix = "{\"viewer\":null," in
  let n = String.length prefix in
  String.sub full n (String.length full - n)

let to_string_for viewer sh = "{\"viewer\":" ^ viewer_json viewer ^ "," ^ sh

let of_string str =
  match of_yojson (Yojson.Safe.from_string str) with
  | Ok snap -> snap
  | Error msg -> failwith ("Snapshot.of_string: " ^ msg)
  | exception Yojson.Json_error msg -> failwith ("Snapshot.of_string: " ^ msg)
