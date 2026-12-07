import { WebSocket } from "ws";
import { chooseKeys, makePersonality } from "./bot-ai.mjs";

const url = process.env.WS_URL ?? "ws://127.0.0.1:9001";
const count = Number(process.env.CLIENTS ?? 200);
const seconds = Number(process.env.SECONDS ?? 600);
const wait = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const random = (min, max) => min + Math.random() * (max - min);
// DODGE=0 brings back the old bots that press random keys.
const dodge = (process.env.DODGE ?? "1") !== "0";
// A dodging bot plans on every DECIDE_EVERY-th snapshot on average (3 = about
// 10 times a second); each bot gets its own reaction speed around that.
const decideEvery = Number(process.env.DECIDE_EVERY ?? 3);

const stats = { snapshots: 0, bytes: 0, errors: 0, closed: 0 };
const sockets = [];
let stopping = false;

function connect(id) {
  return new Promise((resolve, reject) => {
    const ws = new WebSocket(url);
    let accepted = false;

    const timeout = setTimeout(() => {
      ws.terminate();
      reject(new Error(`Timed out waiting for acceptance: ${id}`));
    }, 10_000);

    ws.on("open", () => ws.send(id));
    ws.on("message", (data) => {
      const message = data.toString();

      if (message === "ID_ACCEPTED") {
        accepted = true;
        clearTimeout(timeout);
        resolve(ws);
      } else if (message.startsWith("ID_REJECTED:")) {
        clearTimeout(timeout);
        reject(new Error(`${id}: ${message}`));
        ws.close();
      } else {
        stats.snapshots++;
        stats.bytes += Buffer.byteLength(data);
      }
    });

    ws.on("error", (error) => {
      stats.errors++;
      if (!accepted) {
        clearTimeout(timeout);
        reject(error);
      }
    });
    ws.on("close", () => {
      stats.closed++;
    });
  });
}

// [dodgeBullets(ws)] makes the bot on [ws] read its snapshots and hold the keys
// that bot-ai.mjs chooses, sending only the keys that change. Each bot has its
// own personality (made from its first snapshot, which gives the arena size)
// and its own reaction speed: it plans every [every] snapshots, starting at a
// random one so the bots don't all plan on the same tick.
function dodgeBullets(ws) {
  const keyNames = {
    up: "ArrowUp",
    down: "ArrowDown",
    left: "ArrowLeft",
    right: "ArrowRight",
  };
  const held = { up: false, down: false, left: false, right: false };
  const every = Math.max(1, decideEvery + Math.floor(Math.random() * 3) - 1);
  let seen = Math.floor(Math.random() * every);
  let personality = null;

  ws.on("message", (data) => {
    const text = data.toString();
    if (!text.startsWith("{")) return; // not a snapshot
    seen++;
    if (seen % decideEvery !== 0 || stopping) return;

    let wanted;
    try {
      const snapshot = JSON.parse(text);
      if (personality === null) personality = makePersonality(snapshot.config);
      wanted = chooseKeys(snapshot, personality);
    } catch (error) {
      stats.errors++;
      return;
    }
    // Not playing (dropped, or not a student): let go of every key.
    if (wanted === null) wanted = { up: false, down: false, left: false, right: false };

    for (const key of Object.keys(keyNames)) {
      if (wanted[key] !== held[key] && ws.readyState === WebSocket.OPEN) {
        ws.send(`${wanted[key] ? "KEY_DOWN" : "KEY_UP"}:${keyNames[key]}`);
        held[key] = wanted[key];
      }
    }
  });
}

function simulateMovement(ws) {
  const directions = ["ArrowUp", "ArrowDown", "ArrowLeft", "ArrowRight"];

  void (async () => {
    while (!stopping && ws.readyState === WebSocket.OPEN) {
      const direction = directions[Math.floor(Math.random() * directions.length)];
      ws.send(`KEY_DOWN:${direction}`);
      await wait(random(500, 2000));

      if (ws.readyState === WebSocket.OPEN) ws.send(`KEY_UP:${direction}`);
      await wait(random(500, 2000));
    }
  })();
}

try {
  if (!Number.isInteger(count) || count < 2) {
    throw new Error("CLIENTS must be an integer of at least 2");
  }

  // The first connection becomes the professor.
  const professor = await connect("load-professor");
  sockets.push(professor);

  // Add students gradually. Use a separate run for connection-burst testing.
  for (let i = 1; i < count; i++) {
    sockets.push(await connect(`load-student-${i}`));
    if (i % 25 === 0) console.log(`Connected ${i + 1}/${count}`);
    await wait(50);
  }

  for (const student of sockets.slice(1)) {
    if (dodge) dodgeBullets(student);
    else simulateMovement(student);
  }

  // The professor sees every student, so its latest snapshot gives the report
  // below how the bots are doing.
  let professorView = null;
  professor.on("message", (data) => {
    const text = data.toString();
    if (text.startsWith("{")) professorView = text;
  });

  // Start only after all clients are registered.
  professor.send("START:GAME");

  // The professor tries each attack in turn; ones on cooldown or without enough
  // energy are refused by the server.
  const attacks = [
    "ASSIGNMENTS",
    "CONCURRENCY",
    "RECURSION",
    "PATTERN_MATCHING",
    "PRELIM",
  ];
  let nextAttack = 0;
  const attackTimer = setInterval(() => {
    if (professor.readyState === WebSocket.OPEN) {
      professor.send(`LAUNCH:${attacks[nextAttack]}`);
      nextAttack = (nextAttack + 1) % attacks.length;
    }
  }, 3_000);

  let previous = { time: Date.now(), snapshots: 0, bytes: 0 };
  const reportTimer = setInterval(() => {
    const now = Date.now();
    const elapsed = (now - previous.time) / 1000;
    const snapshotsPerSecond = (stats.snapshots - previous.snapshots) / elapsed;
    const mibPerSecond = (stats.bytes - previous.bytes) / elapsed / (1024 * 1024);

    let game = "";
    if (professorView !== null) {
      const view = JSON.parse(professorView);
      const gpas = view.students.map((s) => s.gpa);
      const average = gpas.reduce((a, b) => a + b, 0) / Math.max(1, gpas.length);
      // Different 16 by 16 spots taken by enrolled students: bots stacked on
      // top of each other share one spot.
      const spots = new Set(
        view.students
          .filter((s) => s.standing[0] === "Enrolled")
          .map((s) => `${Math.floor(s.pos.x / 16)},${Math.floor(s.pos.y / 16)}`),
      ).size;
      game =
        ` | ${view.phase[0]} | enrolled ${view.enrolled}/${gpas.length}` +
        ` | ${spots} spots` +
        ` | average GPA ${average.toFixed(2)} | energy ${view.energy.toFixed(0)}`;
    }
    console.log(
      `${sockets.length} clients | ${snapshotsPerSecond.toFixed(0)} snapshots/s | ` +
        `${mibPerSecond.toFixed(2)} MiB/s | errors=${stats.errors} closed=${stats.closed}` +
        game,
    );

    previous = { time: now, snapshots: stats.snapshots, bytes: stats.bytes };
  }, 5000);

  await wait(seconds * 1000);
  clearInterval(attackTimer);
  clearInterval(reportTimer);
} catch (error) {
  console.error(error);
} finally {
  stopping = true;
  for (const ws of sockets) {
    if (ws.readyState === WebSocket.OPEN) ws.close();
  }
  await wait(1000);
}