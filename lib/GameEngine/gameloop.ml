type key =
  | Up
  | Down
  | Left
  | Right

type event =
  | Key_down of State.student_id * key
  | Key_up of State.student_id * key
  | Disconnect of State.student_id
  | Launch of Pattern.id

type t = {
  state : State.t;
  keys : (State.student_id * State.dir) list;
  launch : Pattern.id option;
  sched : Scheduler.t;
  seed : int;
}

let no_keys : State.dir =
  { up = false; down = false; left = false; right = false }

let create ?(seed = 0) c =
  {
    state = State.init c;
    keys = [];
    launch = None;
    sched = Scheduler.init Scheduler.default_config;
    seed;
  }
let join id ~name lp = { lp with state = State.add_student id ~name lp.state }
let start lp = { lp with state = State.start lp.state }

let key_of_string = function
  | "ArrowUp" -> Some Up
  | "ArrowDown" -> Some Down
  | "ArrowLeft" -> Some Left
  | "ArrowRight" -> Some Right
  | _ -> None

let held id lp =
  match List.assoc_opt id lp.keys with
  | Some d -> d
  | None -> no_keys

let set_key k b (d : State.dir) : State.dir =
  match k with
  | Up -> { d with up = b }
  | Down -> { d with down = b }
  | Left -> { d with left = b }
  | Right -> { d with right = b }

let update_key id k b lp =
  let d = set_key k b (held id lp) in
  { lp with keys = (id, d) :: List.remove_assoc id lp.keys }

let handle e lp =
  match e with
  | Key_down (id, k) -> update_key id k true lp
  | Key_up (id, k) -> update_key id k false lp
  | Disconnect id -> { lp with keys = List.remove_assoc id lp.keys }
  | Launch a -> { lp with launch = Some a }

(** [rng lp] is the random generator for this tick, made from the loop's seed
    and the ticks left, so the same seed and inputs always give the same game
    (and [replay] stays exact). *)
let rng lp = Random.State.make [| lp.seed; State.ticks_left lp.state |]

let tick lp =
  let st = lp.state in
  (* 1. The waiting launch, if any, goes to the scheduler as a press of that
     attack's key (so key 5 launches the Final exam once all three Prelims
     are used). The scheduler refuses it in the lobby, when the key has no
     uses left, before the attack's quarter of the semester, on cooldown, or
     without enough energy. *)
  let sched =
    match lp.launch with
    | None -> lp.sched
    | Some a -> (
        let running = State.phase st = State.Running in
        let quarter =
          Pattern.quarter (State.config st) ~ticks_left:(State.ticks_left st)
        in
        match
          Scheduler.request_key ~running ~quarter (Pattern.key a) lp.sched
        with
        | Ok s -> s
        | Error _ -> lp.sched)
  in
  (* 2. Every running attack adds its bullets for this tick. *)
  let sched, spawned =
    Scheduler.tick (State.config st) ~ticks_left:(State.ticks_left st) (rng lp)
      sched
  in
  (* 3. The round moves on with the students' keys and the new bullets. *)
  {
    lp with
    state = State.step st ~moves:lp.keys ~spawned;
    sched;
    launch = None;
  }

let state lp = lp.state
let scheduler lp = lp.sched

let snapshots lp =
  let snap viewer =
    (viewer, Snapshot.of_state ~sched:lp.sched ~viewer lp.state)
  in
  snap None
  :: List.map
       (fun (s : State.student) -> snap (Some s.id))
       (State.students lp.state)

let replay lp frames =
  List.fold_left
    (fun lp events -> tick (List.fold_left (fun lp e -> handle e lp) lp events))
    lp frames
