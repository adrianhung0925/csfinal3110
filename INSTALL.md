# Installing and trying Survive the Hump Days

These steps take you from the source code to playing a round in your browser. Run every command from the
**repository root** (the folder that contains `INSTALL.md`, `dune-project` and `README.md`) unless a step says
otherwise.

## 1. What you need


WE ONLY TESTED AND RELIABLY RAN WITH SAFARI/MACS. CHROME DID NOT WORK CONSISTENTLY, AND NOT THOROUGHLY TESTED ON WINDOWS!!


| | Tested with | Supported |
|---|---|---|
| Operating system | macOS 15.6 (Apple silicon) | macOS and Linux. On Windows, use WSL (Ubuntu); not tested. |
| OCaml | 5.3.0 | 5.3.0 |
| opam | 2.5.2 | 2.x |
| dune | 3.24.2 | 3.24 or newer |
| Node.js and npm | 24.11.0 and 11.6.1 | Node.js 18 or newer (only for playing in the browser) |
| Python | 3.12.10 | Python 3 (only to serve the web page) |
| Browser | Safari, Chrome | any recent browser |

Install the system tools if you don't have them:

```sh
# macOS (with Homebrew)
brew install opam node python3

# Ubuntu / Debian / WSL
sudo apt install opam nodejs npm python3
```

If `opam` has never been set up on your computer, run `opam init` once and follow its instructions.

## 2. Create a fresh opam switch and install the OCaml packages

```sh
opam switch create csfinal3110 5.3.0
eval $(opam env --switch=csfinal3110)
opam install dune ounit2 js_of_ocaml js_of_ocaml-ppx yojson ppx_deriving_yojson
```

Creating the switch compiles OCaml and takes several minutes. In every new terminal you open later, run
`eval $(opam env --switch=csfinal3110)` first so that terminal uses this switch.

## 3. Build and run the tests

```sh
dune build
dune test
```

Both should finish without errors. `dune test` prints, among other lines:

```
Ran: 221 tests in: ... seconds.
OK
Ran: 31 tests in: ... seconds.
OK
Ran: 1 tests in: ... seconds.
OK
```

plus a list of render checks that each start with `ok`. The 221 tests are the game's rules, attacks, game loop,
snapshots and input messages (`test/test_csfinal3110.ml`); the 31 are the browser's keyboard handling
(`test/client_test.ml`); the 1 starts a real server and connects to it (`test/network_test.ml`).

## 4. Try it: one round on one computer

The game needs **three programs running at the same time**, each in its own terminal window. Start each one from
the repository root, and run `eval $(opam env --switch=csfinal3110)` in each new terminal first.

**Terminal 1: the game server.**

```sh
dune exec bin/server.exe -- server 9000
```

It prints `Server listening on port 9000...` and keeps running.

**Terminal 2: the WebSocket gateway.** Browsers can't talk to the server's TCP port directly, so this small
Node.js program (`gateway/gateway.js`) passes messages between them. Install its one dependency once, then start
it:

```sh
cd gateway
npm install
TCP_PORT=9000 WS_HOST=0.0.0.0 npm start
```

It prints `WebSocket gateway listening on ws://0.0.0.0:9001 -> 127.0.0.1:9000`. (`WS_HOST=0.0.0.0` lets the
page reach the gateway at the computer's network address, not only at `127.0.0.1`.)

**Terminal 3: the web page.**

```sh
dune build demo/demo.bc.js
python3 -m http.server 8000 --bind 0.0.0.0 --directory .
```

**Now play.** Find this computer's address on the local network (on macOS: `ipconfig getifaddr en0`, for example
`10.48.52.215`). Open `http://<local-ip-address>:8000/demo/index.html` in **three browser tabs** and connect each
with a different client ID (type it in the box, then click Connect). On a single computer,
`http://127.0.0.1:8000/demo/index.html` also works.

NOTE: This was only tested and played on a local network. Use outside the same local network would require port forwarding. 

| Tab | Client ID | Role |
|---|---|---|
| 1 | `prof` | The **first** client to connect becomes the **Professor** |
| 2 | `alice` | Student |
| 3 | `bob` | Student |

What should happen:

1. **Lobby.** The student tabs show the arena with a "waiting for the Professor" banner. Students can already
   walk with the **arrow keys** (click inside the page first so it has the keyboard), but nothing can hurt them
   and the timer doesn't run.
2. **Start.** In the Professor's tab, press **Enter**. The 3-minute semester timer starts.
3. **Attacks.** In the Professor's tab, press **1** to **5**: Assignments, Concurrency, Recursion, Pattern
   matching and Prelim. Each costs energy from the bar at the bottom and has a cooldown; an attack you can't
   afford yet is dimmed. Prelim can be used 3 times; after that, key 5 becomes the free, one-time **Final exam**,
   which unlocks in the last quarter of the semester.
4. **Dodge.** In a student's tab, dodge the bullets with the arrow keys. A hit lowers that student's GPA (shown
   on the left) and makes the square blink briefly. At 0.00 the student is dropped and watches the rest of the
   round.
5. **End.** When the timer runs out, or every student is dropped, every tab shows the "Final grades"
   leaderboard.

A server plays **one round**. For another round, stop the server (Ctrl+C in Terminal 1), start it again, and
reload the tabs.

To stop everything, press Ctrl+C in each of the three terminals.

## 5. Optional: play from other computers on the same network

With the programs started as in step 4, each other device on the same network opens
`http://<host-address>:8000/demo/index.html` (the host's local IP address from step 4) and connects with its own
client ID; the page finds the gateway on the same address automatically. Allow `node` and `python3` through the
host's firewall if asked. Some networks,
such as large campus Wi-Fi, block connections between devices; a phone hotspot works.

## 6. Optional: load test with bots

With the server and gateway running (step 4), this connects a Professor bot and 49 student bots that dodge
bullets, starts the round, and prints the server's throughput and the students' average GPA every 5 seconds:

NOTE: the bot logic source code was entirely generated with AI. It is not intended to be a core element of our project, but only a tool used for testing!!

```sh
cd gateway
CLIENTS=50 SECONDS=60 node load-test.mjs
```

## 7. Troubleshooting

| Problem | Fix |
|---|---|
| `dune: command not found`, or packages not found | Run `eval $(opam env --switch=csfinal3110)` in that terminal. |
| `dune test` prints a diff of `csfinal3110.opam` | Run `dune promote`, then `dune test` again. |
| The page says "Connecting..." or "Connection error" | The gateway (Terminal 2) or the server (Terminal 1) isn't running: start both. Check that the gateway was started with `WS_HOST=0.0.0.0` when you open the page at the local IP address. |
| Clicking Connect changes nothing at all | The page's code didn't load. Run `dune build demo/demo.bc.js` from the repository root, check that `http://<address>:8000/_build/default/demo/demo.bc.js` opens, and reload with Cmd+Shift+R. |
| The page doesn't load (404) | Start Terminal 3 from the repository root, not from `gateway/` or your home folder. |
| `Address already in use` | An old copy is still running. Stop it, or use another port (for the server, change `9000` in both Terminal 1 and Terminal 2). |
| Arrow keys do nothing | Click inside the page so it has the keyboard focus. Make sure this tab is a student: the first tab to connect is the Professor, who has no square. |
| Another device can't reach the host | Allow `node` and `python3` through the host's firewall. On macOS, the browser also needs System Settings → Privacy & Security → Local Network. |

## 8. Installation check by a teammate

These instructions were followed on a fresh copy of the code by a teammate who did not write them:

- Tester: Artyom Jhangiryan (NetID aj682)
- Date: December 7, 2026
- Operating system: macOS 27.2.1 (Apple silicon)
- OCaml version (`ocaml -version`): 5.3.0
- Result and any steps that had to be fixed: Followed on a fresh clone of `main`, using an existing OCaml 5.3.0 opam
  switch with the packages from step 2. `dune build` finished with no errors and `dune test` printed
  `Ran: 221 ... OK`, `Ran: 31 ... OK`, `Ran: 1 ... OK` and 15 `ok` render checks. The server, gateway and web
  server each printed the expected line. With three tabs at `http://127.0.0.1:8000/demo/index.html` (`prof`,
  `alice`, `bob`), the first tab became the Professor, Enter started the round, keys 1–4 launched attacks and used
  energy, and a hit lowered a student's GPA. No steps had to be fixed. One note: in the lobby, students can walk
  but their squares are hidden behind the "Waiting for the Professor" screen until the round starts.
