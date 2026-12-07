// The brain of a load-test bot: given the bot's latest snapshot, choose which
// arrow keys to hold so its square dodges the Professor's bullets.
//
// Idea: try a few dozen simple plans ("hold one of the 8 directions for N
// ticks, then stand still", or "stand still"), predict where every bullet will
// be on each future tick (bullets move in straight lines at constant speed),
// and pick the plan that is hit latest, or never. Ties go to the plan that
// keeps the most room from bullets and ends nearest the arena's center. The bot
// only follows the first step of its plan and plans again on the next snapshot,
// so it reacts to new bullets and to Recursion's circles splitting.
//
// This is a testing tool, not part of the game: the server still decides every
// hit. The movement rules copied here (speed, square size, clamping) come from
// the snapshot's config, so they stay in step with State.

// How far ahead a bot looks, in ticks, and how many ticks one prediction step
// covers. A step of 3 ticks never lets a bullet jump over the bot: in 3 ticks
// the fastest bullet and the bot together move less than the smallest bullet
// box plus the bot's square.
export const LOOKAHEAD_TICKS = 60;
export const STEP_TICKS = 3;
// How long a plan holds its direction before standing still.
const HOLD_TICKS = [6, 15, 30, 60];
// Extra room kept around every bullet, in arena units.
const MARGIN = 3;

const DIRECTIONS = [];
for (const dx of [-1, 0, 1]) {
  for (const dy of [-1, 0, 1]) {
    if (dx !== 0 || dy !== 0) DIRECTIONS.push({ dx, dy });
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
// better). [bullets] already have their half extents grown by the bot's half
// size plus MARGIN, so a hit is an overlap of a point with a box.
function scorePlan(me, dir, holdTicks, bullets, config) {
  const half = config.student_size / 2;
  const speed = config.speed;
  let x = me.pos.x;
  let y = me.pos.y;
  let firstHit = LOOKAHEAD_TICKS + STEP_TICKS; // "never hit"
  let minRoom = 100; // smallest distance to any bullet box, capped

  for (let t = STEP_TICKS; t <= LOOKAHEAD_TICKS; t += STEP_TICKS) {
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

  const fromCenter = Math.hypot(x - config.arena_w / 2, y - config.arena_h / 2);
  return firstHit * 1000 + minRoom * 2 - fromCenter * 0.2;
}

// [chooseKeys(snapshot)] is the arrow keys the bot should hold now, as
// { up, down, left, right } booleans, or null if the bot is not a playing
// student (not in the snapshot, or dropped).
export function chooseKeys(snapshot) {
  const me = snapshot.students.find((s) => s.id === snapshot.viewer);
  if (!me || me.standing[0] !== "Enrolled") return null;

  const config = snapshot.config;
  const grow = config.student_size / 2 + MARGIN;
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

  let best = { dx: 0, dy: 0 };
  let bestScore = scorePlan(me, best, 0, bullets, config);
  for (const dir of DIRECTIONS) {
    for (const hold of HOLD_TICKS) {
      const score = scorePlan(me, dir, hold, bullets, config);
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
