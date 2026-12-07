// The brain of a load-test bot: given the bot's latest snapshot, choose which
// arrow keys to hold so its square dodges the Professor's bullets.
//
// Idea: try a few dozen simple plans ("hold one of the 8 directions for N
// ticks, then stand still", or "stand still"), predict where every bullet will
// be on each future tick (bullets move in straight lines at constant speed),
// and pick the plan that is hit latest, or never. Among plans that are equally
// safe, each bot prefers what its personality likes: room around it, being
// near its own home spot, and not standing on top of other students, plus a
// little random noise. The bot only follows the first step of its plan and
// plans again on a later snapshot, so it reacts to new bullets and to
// Recursion's circles splitting.
//
// This is a testing tool, not part of the game: the server still decides every
// hit. The movement rules used here (speed, square size, clamping) come from
// the snapshot's config, so they stay in step with State.

// How many ticks one prediction step covers. A step of 3 ticks never lets a
// bullet jump over the bot: in 3 ticks the fastest bullet and the bot together
// move less than the smallest bullet box plus the bot's square.
export const STEP_TICKS = 3;
// How long a plan holds its direction before standing still.
const HOLD_TICKS = [6, 15, 30, 60];
// Other students closer than this to where a plan ends count as a crowd.
const CROWD_RADIUS = 40;

const DIRECTIONS = [];
for (const dx of [-1, 0, 1]) {
  for (const dy of [-1, 0, 1]) {
    if (dx !== 0 || dy !== 0) DIRECTIONS.push({ dx, dy });
  }
}

const between = (random, lo, hi) => lo + random() * (hi - lo);

// The three kinds of bot. Every number is a range; each bot draws its own
// value, so no two bots of the same kind behave exactly alike.
//   cautious: keeps a wide margin, looks far ahead, stays near its home spot.
//   bold:     a thin margin and a short lookahead, so it cuts close to bullets.
//   wanderer: picks a new home spot every few seconds and roams the arena.
const STYLES = {
  cautious: {
    margin: [6, 10],
    lookahead: [60, 75],
    room: [2, 4],
    home: [0.3, 0.5],
    crowd: [1, 2],
    noise: [5, 20],
  },
  bold: {
    margin: [1, 3],
    lookahead: [30, 45],
    room: [0.5, 1.5],
    home: [0.1, 0.3],
    crowd: [0.5, 1.5],
    noise: [20, 60],
  },
  wanderer: {
    margin: [3, 6],
    lookahead: [45, 60],
    room: [1, 2],
    home: [0.4, 0.8],
    crowd: [1, 2],
    noise: [10, 40],
  },
};

// [randomHome(config, random)] is a random spot away from the walls.
function randomHome(config, random) {
  return {
    x: between(random, 60, config.arena_w - 60),
    y: between(random, 60, config.arena_h - 60),
  };
}

// [makePersonality(config, random)] is a new bot's personality: one of the
// three styles, with its own numbers and its own home spot. [random] returns a
// number in [0, 1), like Math.random.
export function makePersonality(config, random = Math.random) {
  const names = Object.keys(STYLES);
  const style = names[Math.floor(random() * names.length)];
  const ranges = STYLES[style];
  const draw = (key) => between(random, ranges[key][0], ranges[key][1]);
  return {
    style,
    margin: draw("margin"),
    lookahead: Math.round(draw("lookahead") / STEP_TICKS) * STEP_TICKS,
    room: draw("room"),
    home: draw("home"),
    crowd: draw("crowd"),
    noise: draw("noise"),
    homeSpot: randomHome(config, random),
    random,
  };
}

// [wander(personality, config)] gives a wanderer a new home spot now and then
// (about every 5 seconds when it plans 10 times a second).
function wander(personality, config) {
  if (personality.style === "wanderer" && personality.random() < 0.02) {
    personality.homeSpot = randomHome(config, personality.random);
  }
}

// [shapeHalfExtents(shape)] is the half width and half height of a bullet's
// bounding box. Shapes arrive as JSON like ["Circle", {"radius": 24}],
// ["Rect", {"w": 40, "h": 12}] or ["Text", {"text": "A1", "cell": 8}]. A word is
// treated as its whole box (5 by 7 cells per letter plus 1-cell gaps, as in
// Shape.text_size), which is a little cautious but simple.
export function shapeHalfExtents(shape) {
  const [kind, s] = shape;
  if (kind === "Circle") return [s.radius, s.radius];
  if (kind === "Rect") return [s.w / 2, s.h / 2];
  const n = s.text.length;
  const cols = n === 0 ? 0 : n * 5 + (n - 1);
  return [(cols * s.cell) / 2, (7 * s.cell) / 2];
}

// [scorePlan(...)] simulates one plan and returns how good it is (higher is
// better). Being hit later always wins (1000 points per tick); the rest only
// separates plans that are equally safe. [bullets] already have their half
// extents grown by the bot's half size plus its margin, so a hit is a point
// inside a box. [others] are the other students' positions.
function scorePlan(me, dir, holdTicks, bullets, others, config, p) {
  const half = config.student_size / 2;
  const speed = config.speed;
  let x = me.pos.x;
  let y = me.pos.y;
  let firstHit = p.lookahead + STEP_TICKS; // "never hit"
  let minRoom = 100; // smallest distance to any bullet box, capped

  for (let t = STEP_TICKS; t <= p.lookahead; t += STEP_TICKS) {
    // Move for the part of this step that is still within the hold time.
    const moving = Math.max(0, Math.min(STEP_TICKS, holdTicks - (t - STEP_TICKS)));
    x = Math.min(config.arena_w - half, Math.max(half, x + dir.dx * speed * moving));
    y = Math.min(config.arena_h - half, Math.max(half, y + dir.dy * speed * moving));

    for (const b of bullets) {
      const gapX = Math.abs(x - (b.x + b.vx * t)) - b.hw;
      const gapY = Math.abs(y - (b.y + b.vy * t)) - b.hh;
      if (gapX < 0 && gapY < 0) {
        firstHit = t;
        break;
      }
      const room = Math.max(gapX, gapY);
      if (room < minRoom) minRoom = room;
    }
    if (firstHit === t) break;
  }

  // How crowded the end of the plan is: closer neighbours count more.
  let crowd = 0;
  for (const o of others) {
    const d = Math.hypot(x - o.x, y - o.y);
    if (d < CROWD_RADIUS) crowd += CROWD_RADIUS - d;
  }

  const fromHome = Math.hypot(x - p.homeSpot.x, y - p.homeSpot.y);
  return (
    firstHit * 1000 +
    minRoom * p.room -
    fromHome * p.home -
    crowd * p.crowd +
    p.random() * p.noise
  );
}

// [chooseKeys(snapshot, personality)] is the arrow keys the bot should hold
// now, as { up, down, left, right } booleans, or null if the bot is not a
// playing student (not in the snapshot, or dropped).
export function chooseKeys(snapshot, personality) {
  const me = snapshot.students.find((s) => s.id === snapshot.viewer);
  if (!me || me.standing[0] !== "Enrolled") return null;

  const config = snapshot.config;
  const p = personality;
  wander(p, config);

  const grow = config.student_size / 2 + p.margin;
  const bullets = snapshot.bullets.map((b) => {
    const [hw, hh] = shapeHalfExtents(b.shape);
    return {
      x: b.center.x,
      y: b.center.y,
      vx: b.vel.x,
      vy: b.vel.y,
      hw: hw + grow,
      hh: hh + grow,
    };
  });
  const others = snapshot.students
    .filter((s) => s.id !== me.id && s.standing[0] === "Enrolled")
    .map((s) => s.pos);

  let best = { dx: 0, dy: 0 };
  let bestScore = scorePlan(me, best, 0, bullets, others, config, p);
  for (const dir of DIRECTIONS) {
    for (const hold of HOLD_TICKS) {
      const score = scorePlan(me, dir, hold, bullets, others, config, p);
      if (score > bestScore) {
        bestScore = score;
        best = dir;
      }
    }
  }
  return {
    up: best.dy < 0,
    down: best.dy > 0,
    left: best.dx < 0,
    right: best.dx > 0,
  };
}
