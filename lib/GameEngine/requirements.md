Game engine (State, Shape, Pattern, Scheduler)

These are the functions the game engine provides. The .mli files have the full details. Everything here is pure:
each function returns a new value instead of changing a global game state, so the loop keeps the current round
in its own variable.


State: the rules of one round

Creates a round in the lobby with the given settings (arena size, speed, starting GPA, timer length)

init : config -> t

Adds a student by their int id and username. Works in the lobby and while the round is running (for networker)

add_student : student_id -> name:string -> t -> t

Starts the semester. Only works once, when the professor presses start

start : t -> t

Advances the round by one tick. moves is the arrow keys each student is holding, spawned is the new bullets from
the scheduler. In the lobby students can only walk around: no bullets, no hits and the timer does not run

step : t -> moves:(student_id * dir) list -> spawned:bullet list -> t

Read functions for the renderer, the snapshot and the networker

config, phase, students, find_student, bullets, ticks_left, enrolled_count, kills, leaderboard


Shape: what a bullet looks like

A bullet is a circle, a rectangle or a word in the block font

type t = Circle | Rect | Text

Checks if a bullet touches a student's square. For words only the drawn letters hurt, not the gaps

hits_square : t -> dx:float -> dy:float -> half:float -> bool

Gives the size of a word and its lit cells, so the renderer draws exactly what hurts

text_size : string -> int * int
text_cells : string -> (int * int) list


Pattern: the professor's attacks

The five attacks, on keys 1 to 5: Assignments, Concurrency, Recursion, Pattern matching, Prelim

type id = Assignments | Concurrency | Recursion | Pattern_matching | Prelim

Turns a number key into an attack and back

key : id -> int
of_key : int -> id option

The energy cost, cooldown and how long each attack lasts

cost, cooldown, duration

Gives the bullets an attack makes on one tick of its run. ticks_left is how much of the semester is left:
Assignments start as A1 and get bigger and faster each quarter of the semester, up to A4

bullets_at : id -> elapsed:int -> ticks_left:int -> config -> Random.State.t -> bullet list


Scheduler: the professor's energy bar

Starts with a full energy bar (100) that refills a little every tick

init : config -> t

The professor tries to launch an attack. It is refused if the game has not started, the attack is on cooldown,
or there is not enough energy

request : running:bool -> Pattern.id -> t -> (t, reject) result

Runs one tick: refills energy, counts down cooldowns, and returns the bullets from every running attack, which go
into State.step

tick : State.config -> ticks_left:int -> Random.State.t -> t -> t * bullet list

Read functions for the professor's attack bar

energy, cooldown_left, running


What the game engine needs from the others

A unique int id for every student. The server keeps the same id when someone reconnects

The first player to connect is the professor. The professor has no square, sees the whole arena, and is the only
one who can press start or launch attacks

Each tick, call Scheduler.request first if the professor pressed a key, then Scheduler.tick, then State.step

No Unix or threads in this folder, because it is also compiled for the browser


What changed from the first version of this file

get_game_state / set_game_state: not needed anymore, the loop keeps the round and State.step returns the next one

initialize_players: replaced by add_student, one student at a time with an int id

process_movement: replaced by the moves list in State.step

process_raw_input_to_player_direction: handled by Input and Input_message on the client side

get_players: replaced by students, which also has each student's name, GPA and standing

get_projectiles: replaced by bullets, where each bullet has a Shape instead of a char

get_professor: replaced by Scheduler.energy and cooldown_left, no professor faces for now

process_special_action: not planned for now
