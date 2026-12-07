open OUnit2

let c = State.default_config
let rng () = Random.State.make [| 0 |]
let full () = Scheduler.init Scheduler.default_config

let pp_reject r =
  match r with
  | Scheduler.Not_running -> "Not_running"
  | Scheduler.On_cooldown n -> "On_cooldown " ^ string_of_int n
  | Scheduler.Not_enough_energy -> "Not_enough_energy"

(** [launch a s] is [s] after successfully launching [a]; fails the test if it
    is refused. *)
let launch a s =
  match Scheduler.request ~running:true a s with
  | Ok s -> s
  | Error r -> assert_failure ("refused: " ^ pp_reject r)

(** [refused a s expected] checks that launching [a] in [s] is refused for
    reason [expected]. *)
let refused ?(running = true) a s expected =
  match Scheduler.request ~running a s with
  | Ok _ -> assert_failure "expected a refusal"
  | Error r -> assert_equal expected r ~printer:pp_reject

(** [ticks n s] is [s] after [n] calls to [tick], ignoring the bullets. *)
let rec ticks n s =
  if n = 0 then s else ticks (n - 1) (fst (Scheduler.tick c ~ticks_left:c.semester_ticks (rng ()) s))

let energy_is expected s =
  assert_equal expected (Scheduler.energy s) ~printer:string_of_float

let tests =
  "Scheduler"
  >::: [
         ( "init: full bar, nothing cooling down or running" >:: fun _ ->
           let s = full () in
           energy_is 100. s;
           List.iter
             (fun a ->
               assert_equal 0
                 (Scheduler.cooldown_left a s)
                 ~printer:string_of_int)
             Pattern.all;
           assert_equal [] (Scheduler.running s) );
         ( "init rejects a bad config" >:: fun _ ->
           assert_raises (Invalid_argument "Scheduler.init: max_energy <= 0")
             (fun () ->
               Scheduler.init { max_energy = 0.; refill_per_tick = 0.4 }) );
         ( "no launches outside a running round" >:: fun _ ->
           refused ~running:false Pattern.Assignments (full ())
             Scheduler.Not_running );
         ( "a launch burns energy and starts the cooldown" >:: fun _ ->
           let s = launch Pattern.Assignments (full ()) in
           energy_is 85. s;
           assert_equal 30
             (Scheduler.cooldown_left Pattern.Assignments s)
             ~printer:string_of_int;
           assert_equal [ Pattern.Assignments ] (Scheduler.running s) );
         ( "the example from scheduler.mli" >:: fun _ ->
           let s = launch Pattern.Prelim (full ()) in
           energy_is 20. s;
           refused Pattern.Concurrency s Scheduler.Not_enough_energy;
           energy_is 5. (launch Pattern.Assignments s) );
         ( "a refusal changes nothing" >:: fun _ ->
           let s = launch Pattern.Prelim (full ()) in
           refused Pattern.Concurrency s Scheduler.Not_enough_energy;
           energy_is 20. s );
         ( "cooldown is reported, and checked before energy" >:: fun _ ->
           let s = launch Pattern.Assignments (full ()) in
           refused Pattern.Assignments s (Scheduler.On_cooldown 30);
           refused Pattern.Assignments (ticks 1 s) (Scheduler.On_cooldown 29) );
         ( "relaunch exactly cooldown ticks later" >:: fun _ ->
           (* Launched on tick T (request, then tick); 29 more ticks is still
              one short, 30 is ready. *)
           let s = ticks 1 (launch Pattern.Assignments (full ())) in
           refused Pattern.Assignments (ticks 28 s) (Scheduler.On_cooldown 1);
           ignore (launch Pattern.Assignments (ticks 29 s)) );
         ( "energy refills and stops at the maximum" >:: fun _ ->
           let s = launch Pattern.Assignments (full ()) in
           (* 100 - 15 + 0.133 = 85.133 *)
           energy_is 85.133 (ticks 1 s);
           energy_is 100. (ticks 1 (full ())) );
         ( "refilling lands exactly on the cost" >:: fun _ ->
           (* With a refill of 0.4: 20 + 25 * 0.4 = 30, exactly Recursion's cost.
              Without rounding, the float sum would be 29.999..., and Recursion
              would be refused. *)
           let full_04 () =
             Scheduler.init { Scheduler.default_config with refill_per_tick = 0.4 }
           in
           let s = ticks 25 (launch Pattern.Prelim (full_04 ())) in
           energy_is 30. s;
           energy_is 0. (launch Pattern.Recursion s) );
         ( "a run stops after its duration" >:: fun _ ->
           let s = launch Pattern.Assignments (full ()) in
           assert_equal [ Pattern.Assignments ] (Scheduler.running (ticks 89 s));
           assert_equal [] (Scheduler.running (ticks 90 s)) );
         ( "attacks can overlap, earliest first" >:: fun _ ->
           let s =
             launch Pattern.Concurrency (launch Pattern.Assignments (full ()))
           in
           assert_equal
             [ Pattern.Assignments; Pattern.Concurrency ]
             (Scheduler.running s) );
         ( "tick produces the running attacks' bullets" >:: fun _ ->
           let s = launch Pattern.Assignments (full ()) in
           let _, bullets = Scheduler.tick c ~ticks_left:c.semester_ticks (rng ()) s in
           assert_equal 1 (List.length bullets) ~printer:string_of_int;
           let _, none = Scheduler.tick c ~ticks_left:c.semester_ticks (rng ()) (full ()) in
           assert_equal [] none );
       ]
