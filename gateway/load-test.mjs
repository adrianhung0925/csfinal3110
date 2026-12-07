import { WebSocket } from "ws";

const url = process.env.WS_URL ?? "ws://127.0.0.1:9001";
const count = Number(process.env.CLIENTS ?? 200);
const seconds = Number(process.env.SECONDS ?? 600);
const wait = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const random = (min, max) => min + Math.random() * (max - min);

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

  for (const student of sockets.slice(1)) simulateMovement(student);

  // Start only after all clients are registered.
  professor.send("START_GAME");

  const attackTimer = setInterval(() => {
    if (professor.readyState === WebSocket.OPEN) {
      professor.send("LAUNCH:ASSIGNMENTS");
    }
  }, 12_000);

  let previous = { time: Date.now(), snapshots: 0, bytes: 0 };
  const reportTimer = setInterval(() => {
    const now = Date.now();
    const elapsed = (now - previous.time) / 1000;
    const snapshotsPerSecond = (stats.snapshots - previous.snapshots) / elapsed;
    const mibPerSecond = (stats.bytes - previous.bytes) / elapsed / (1024 * 1024);

    console.log(
      `${sockets.length} clients | ${snapshotsPerSecond.toFixed(0)} snapshots/s | ` +
      `${mibPerSecond.toFixed(2)} MiB/s | errors=${stats.errors} closed=${stats.closed}`,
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