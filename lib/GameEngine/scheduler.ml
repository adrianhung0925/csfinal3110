type config = {
  max_energy : float;
  refill_per_tick : float;
}

type run = {
  attack : Pattern.id;
  elapsed : int;  (** ticks since this run was launched *)
}
(** One launch of an attack that is still producing bullets. *)

type t = {
  config : config;
  energy : float;
  cooldowns : (Pattern.id * int) list;
      (** Ticks left before each attack can be launched again; every attack in
          [Pattern.every] appears exactly once. *)
  runs : run list;  (** Launched earliest first. *)
  launches : (Pattern.id * int) list;
      (** How many times each attack has been launched this round; every attack
          in [Pattern.every] appears exactly once. *)
}

(* Representation invariant: [0 <= energy <= config.max_energy]; every cooldown
   is nonnegative; every run has [0 <= elapsed < Pattern.duration attack]. *)

type reject =
  | Not_running
  | No_uses_left
  | Too_early
  | On_cooldown of int
  | Not_enough_energy

let default_config = { max_energy = 100.; refill_per_tick = 0.267 }

let init c =
  if c.max_energy <= 0. then invalid_arg "Scheduler.init: max_energy <= 0"
  else if c.refill_per_tick < 0. then
    invalid_arg "Scheduler.init: refill_per_tick < 0"
  else
    {
      config = c;
      energy = c.max_energy;
      cooldowns = List.map (fun a -> (a, 0)) Pattern.every;
      runs = [];
      launches = List.map (fun a -> (a, 0)) Pattern.every;
    }

(** [round3 e] is [e] rounded to three decimal places. Energy is rounded after
    every change so that repeated float additions such as [0.4] land exactly on
    values like [30.], and an attack costing exactly the current energy is not
    refused because of a tiny rounding error. *)
let round3 e = Float.round (e *. 1000.) /. 1000.

let cooldown_left a s =
  match List.assoc_opt a s.cooldowns with
  | Some n -> n
  | None -> 0

let launches a s =
  match List.assoc_opt a s.launches with
  | Some n -> n
  | None -> 0

let uses_left a s =
  match Pattern.max_uses a with
  | None -> None
  | Some n -> Some (max 0 (n - launches a s))

let request ~running ~quarter a s =
  let left = cooldown_left a s in
  if not running then Error Not_running
  else if uses_left a s = Some 0 then Error No_uses_left
  else if quarter < Pattern.from_quarter a then Error Too_early
  else if left > 0 then Error (On_cooldown left)
  else if s.energy < Pattern.cost a then Error Not_enough_energy
  else
    Ok
      {
        s with
        energy = round3 (s.energy -. Pattern.cost a);
        cooldowns =
          List.map
            (fun (b, n) -> if b = a then (b, Pattern.cooldown a) else (b, n))
            s.cooldowns;
        runs = s.runs @ [ { attack = a; elapsed = 0 } ];
        launches =
          List.map
            (fun (b, n) -> if b = a then (b, n + 1) else (b, n))
            s.launches;
      }

let on_key k s =
  List.find_opt
    (fun a -> Pattern.key a = k && uses_left a s <> Some 0)
    Pattern.every

let request_key ~running ~quarter k s =
  match on_key k s with
  | Some a -> request ~running ~quarter a s
  | None -> if running then Error No_uses_left else Error Not_running

let tick c ~ticks_left rng s =
  (* Ask the runs for their bullets in launch order, so the random draws always
     happen in the same order. *)
  let bullets =
    List.fold_left
      (fun acc r ->
        acc @ Pattern.bullets_at r.attack ~elapsed:r.elapsed ~ticks_left c rng)
      [] s.runs
  in
  let runs =
    List.filter
      (fun r -> r.elapsed < Pattern.duration r.attack)
      (List.map (fun r -> { r with elapsed = r.elapsed + 1 }) s.runs)
  in
  let cooldowns = List.map (fun (a, n) -> (a, max 0 (n - 1))) s.cooldowns in
  let energy =
    Float.min s.config.max_energy
      (round3 (s.energy +. s.config.refill_per_tick))
  in
  ({ s with energy; cooldowns; runs }, bullets)

let config s = s.config
let energy s = s.energy
let running s = List.map (fun r -> r.attack) s.runs
