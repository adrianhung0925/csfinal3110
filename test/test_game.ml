(** A whole round played through State, Pattern, and Scheduler together, in the
    order the server loop will call them (CLAUDE.md section 7.6), checking the
    game's rules after every tick. *)

open OUnit2

(** [step_world rng ~moves ~key (st, sched)] is one server tick: the Professor's
    key (if any) is requested first, then the scheduler ticks, then the state
    steps with the new bullets. *)
let step_world rng ~moves ~key (st, sched) =
  let running = State.phase st = State.Running in
  let sched =
    match Option.bind key Pattern.of_key with
    | None -> sched
    | Some a -> (
        let quarter =
          Pattern.quarter (State.config st) ~ticks_left:(State.ticks_left st)
        in
        match Scheduler.request ~running ~quarter a sched with
        | Ok s -> s
        | Error _ -> sched)
  in
  let sched, spawned = Scheduler.tick (State.config st) ~ticks_left:(State.ticks_left st) rng sched in
  (State.step st ~moves ~spawned, sched)

(** [moves_at t] is the keys of four students on tick [t]: each one walks in a
    different direction and changes every 40 ticks. *)
let moves_at t : (State.student_id * State.dir) list =
  let dir k =
    match (k + (t / 40)) mod 4 with
    | 0 -> { State.up = true; down = false; left = false; right = false }
    | 1 -> { State.up = false; down = false; left = false; right = true }
    | 2 -> { State.up = false; down = true; left = true; right = false }
    | _ -> { State.up = false; down = true; left = false; right = false }
  in
  List.map (fun id -> (id, dir id)) [ 1; 2; 3; 4 ]

(** [play seed check] plays a full round with generator [seed], the Professor
    pressing keys 1, 2, 3, 4, 5 in turn every 20 ticks, and calls [check] on the
    state after every tick. It is the final state. *)
let play seed check =
  let rng = Random.State.make [| seed |] in
  let st =
    List.fold_left
      (fun st id -> State.add_student id ~name:("s" ^ string_of_int id) st)
      (State.init State.default_config)
      [ 1; 2; 3; 4 ]
  in
  let rec go t world =
    let st, _ = world in
    if State.phase st = State.Finished || t > 6000 then st
    else
      let key = if t mod 20 = 0 then Some (1 + (t / 20 mod 5)) else None in
      let world = step_world rng ~moves:(moves_at t) ~key world in
      check (fst world);
      go (t + 1) world
  in
  go 0 (State.start st, Scheduler.init Scheduler.default_config)

(** [check_rules st] checks the representation invariants and documented
    guarantees of [st] through its public functions. *)
let check_rules st =
  let c = State.config st in
  let half = c.student_size /. 2. in
  List.iter
    (fun (s : State.student) ->
      assert_bool "square inside the arena"
        (s.pos.x >= half
        && s.pos.x <= c.arena_w -. half
        && s.pos.y >= half
        && s.pos.y <= c.arena_h -. half);
      assert_bool "GPA in range" (s.gpa >= 0. && s.gpa <= c.start_gpa);
      assert_bool "dropped exactly at 0.0"
        (s.standing = State.Dropped = (s.gpa = 0.));
      assert_bool "invulnerability in range"
        (s.invuln >= 0 && s.invuln <= c.invuln_ticks))
    (State.students st);
  assert_bool "ticks_left in range"
    (State.ticks_left st >= 0 && State.ticks_left st <= c.semester_ticks);
  assert_equal
    (List.length (State.students st))
    (State.kills st + State.enrolled_count st)
    ~printer:string_of_int

let tests =
  "Whole round"
  >::: [
         ( "the rules hold on every tick" >:: fun _ ->
           let final = play 11 check_rules in
           assert_equal State.Finished (State.phase final) );
         ( "students actually get hit" >:: fun _ ->
           let final = play 11 ignore in
           assert_bool "someone lost GPA"
             (List.exists
                (fun (s : State.student) -> s.gpa < 4.0)
                (State.students final)) );
         ( "the same seed replays the same round" >:: fun _ ->
           let a = play 23 ignore and b = play 23 ignore in
           assert_equal (State.students a) (State.students b);
           assert_equal (State.bullets a) (State.bullets b);
           assert_equal (State.ticks_left a) (State.ticks_left b) );
       ]
