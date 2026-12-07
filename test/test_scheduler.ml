open OUnit2

let c = State.default_config
let rng () = Random.State.make [| 0 |]
let full () = Scheduler.init Scheduler.default_config

let pp_reject r =
  match r with
  | Scheduler.Not_running -> "Not_running"
  | Scheduler.No_uses_left -> "No_uses_left"
  | Scheduler.Too_early -> "Too_early"
  | Scheduler.On_cooldown n -> "On_cooldown " ^ string_of_int n
  | Scheduler.Not_enough_energy -> "Not_enough_energy"

(** [launch a s] is [s] after successfully launching [a] in the first quarter
    of the semester; fails the test if it is refused. *)
let launch a s =
  match Scheduler.request ~running:true ~quarter:1 a s with
  | Ok s -> s
  | Error r -> assert_failure ("refused: " ^ pp_reject r)

(** [refused a s expected] checks that launching [a] in [s] (in the first
    quarter, unless [quarter] says otherwise) is refused for reason
    [expected]. *)
let refused ?(running = true) ?(quarter = 1) a s expected =
  match Scheduler.request ~running ~quarter a s with
  | Ok _ -> assert_failure "expected a refusal"
  | Error r -> assert_equal expected r ~printer:pp_reject

(** [ticks n s] is [s] after [n] calls to [tick], ignoring the bullets. *)
let rec ticks n s =
  if n = 0 then s else ticks (n - 1) (fst (Scheduler.tick c ~ticks_left:c.semester_ticks (rng ()) s))

let energy_is expected s =
  assert_equal expected (Scheduler.energy s) ~printer:string_of_float

(** [refill s] is [s] after 375 ticks: enough to refill an empty bar (375 *
    0.267 = 100.125, capped at 100) and to finish a Prelim's 150-tick
    cooldown. *)
let refill s = ticks 375 s

(** [uses a s] is [Scheduler.uses_left a s] as text, for messages. *)
let uses a s =
  match Scheduler.uses_left a s with
  | Some n -> string_of_int n
  | None -> "None"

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
           (* 100 - 30 = 70; Prelim costs 100, so it is refused; 70 - 50 = 20. *)
           let s = launch Pattern.Recursion (full ()) in
           energy_is 70. s;
           refused Pattern.Prelim s Scheduler.Not_enough_energy;
           energy_is 20. (launch Pattern.Pattern_matching s) );
         ( "a refusal changes nothing" >:: fun _ ->
           let s = launch Pattern.Pattern_matching (launch Pattern.Recursion (full ())) in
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
           (* 100 - 15 + 0.267 = 85.267 *)
           energy_is 85.267 (ticks 1 s);
           energy_is 100. (ticks 1 (full ())) );
         ( "refilling lands exactly on the cost" >:: fun _ ->
           (* With a refill of 0.4: Prelim empties the bar, then 75 * 0.4 = 30,
              exactly Recursion's cost. Without rounding, the float sum would be
              29.999..., and Recursion would be refused. *)
           let full_04 () =
             Scheduler.init { Scheduler.default_config with refill_per_tick = 0.4 }
           in
           let s = ticks 75 (launch Pattern.Prelim (full_04 ())) in
           energy_is 30. s;
           energy_is 0. (launch Pattern.Recursion s) );
         ( "Prelim can be launched 3 times a round" >:: fun _ ->
           (* Prelim empties the bar. Refilling 0.267 per tick: 374 ticks give
              99.858 and 375 give 100.125, capped at 100, which is also past the
              150-tick cooldown. *)
           let s0 = full () in
           assert_equal "3" (uses Pattern.Prelim s0) ~printer:Fun.id;
           let s1 = launch Pattern.Prelim s0 in
           energy_is 0. s1;
           assert_equal "2" (uses Pattern.Prelim s1) ~printer:Fun.id;
           energy_is 100. (refill s1);
           let s3 = launch Pattern.Prelim (refill (launch Pattern.Prelim (refill s1))) in
           assert_equal "0" (uses Pattern.Prelim s3) ~printer:Fun.id;
           (* A full bar and no cooldown, but no uses left. *)
           let s4 = refill s3 in
           energy_is 100. s4;
           refused Pattern.Prelim s4 Scheduler.No_uses_left;
           energy_is 100. s4 );
         ( "no uses left is reported before the cooldown" >:: fun _ ->
           let s = launch Pattern.Prelim (refill (launch Pattern.Prelim
             (refill (launch Pattern.Prelim (full ()))))) in
           refused Pattern.Prelim s Scheduler.No_uses_left );
         ( "the Final exam is free, but only in the last quarter" >:: fun _ ->
           refused ~quarter:1 Pattern.Final_exam (full ()) Scheduler.Too_early;
           refused ~quarter:3 Pattern.Final_exam (full ()) Scheduler.Too_early;
           (* Free: launching it from an empty bar leaves the bar empty. *)
           let empty = launch Pattern.Prelim (full ()) in
           energy_is 0. empty;
           match Scheduler.request ~running:true ~quarter:4 Pattern.Final_exam empty with
           | Ok s -> energy_is 0. s
           | Error r -> assert_failure ("refused: " ^ pp_reject r) );
         ( "key 5 is Prelim, then the Final exam, then nothing" >:: fun _ ->
           let press quarter s =
             match Scheduler.request_key ~running:true ~quarter 5 s with
             | Ok s -> s
             | Error r -> assert_failure ("refused: " ^ pp_reject r)
           in
           let press_refused quarter s expected =
             match Scheduler.request_key ~running:true ~quarter 5 s with
             | Ok _ -> assert_failure "expected a refusal"
             | Error r -> assert_equal expected r ~printer:pp_reject
           in
           let s0 = full () in
           assert_equal (Some Pattern.Prelim) (Scheduler.on_key 5 s0);
           let s3 = press 1 (refill (press 1 (refill (press 1 s0)))) in
           assert_equal "0" (uses Pattern.Prelim s3) ~printer:Fun.id;
           (* All three Prelims are used: key 5 now holds the Final exam, which
              is refused until the last quarter, and then free. *)
           assert_equal (Some Pattern.Final_exam) (Scheduler.on_key 5 s3);
           press_refused 3 s3 Scheduler.Too_early;
           let s4 = press 4 s3 in
           energy_is 0. s4;
           assert_equal [ Pattern.Prelim; Pattern.Final_exam ]
             (Scheduler.running s4);
           (* The Final exam is used too: key 5 does nothing, forever. *)
           assert_equal None (Scheduler.on_key 5 s4);
           press_refused 4 (refill s4) Scheduler.No_uses_left;
           match Scheduler.request_key ~running:false ~quarter:4 5 s4 with
           | Ok _ -> assert_failure "expected a refusal"
           | Error r -> assert_equal Scheduler.Not_running r ~printer:pp_reject );
         ( "other keys always launch the same attack" >:: fun _ ->
           List.iter
             (fun k ->
               assert_equal (Pattern.of_key k) (Scheduler.on_key k (full ())))
             [ 1; 2; 3; 4 ];
           assert_equal None (Scheduler.on_key 9 (full ())) );
         ( "other attacks have no limit" >:: fun _ ->
           List.iter
             (fun a ->
               if a <> Pattern.Prelim then
                 assert_equal None (Scheduler.uses_left a (full ())))
             Pattern.all;
           (* Assignments 5 times in a row, each after its 30-tick cooldown. *)
           let rec again n s =
             if n = 0 then s else again (n - 1) (ticks 30 (launch Pattern.Assignments s))
           in
           ignore (launch Pattern.Assignments (again 5 (full ()))) );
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
