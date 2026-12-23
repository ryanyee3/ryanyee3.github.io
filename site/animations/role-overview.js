// Reinforcement learning loop for user growth: the agent (left, marked with a
// slanted parallelogram) sends an action along the top. It brings in new users
// (right), and what they do flows back to the agent along the bottom.
// Each lap wins more users than the last: one, then two, then three.

const AGENT_X = 110;
const ENV_X = 410;
const MID = 90;
const HALF = 36;

const LAPS = 3;
const STEPS = 90;

// Upper arrow: up from the agent, across, and down to the users
const START_Y = 46;
const TOP_Y = 24;
const R = 16;
const RISE = START_Y - TOP_Y - R;
const ARC = (Math.PI / 2) * R;
const ACROSS = ENV_X - AGENT_X - 2 * R;
const TOTAL = 2 * (RISE + ARC) + ACROSS;

// The chart of users: one column per lap, one person taller each time
const COLUMN = 26;
const ROW = 24;
const FIRST_HEAD_Y = 110;
const SHOULDER = 7;

const clamp = (v) => Math.max(0, Math.min(1, v));
const ease = (v) => v * v * (3 - 2 * v);
const f = (v) => v.toFixed(1);

const actionAt = (s) => {
  let d = clamp(s) * TOTAL;
  if (d <= RISE) return [AGENT_X, START_Y - d];
  d -= RISE;
  if (d <= ARC) {
    const a = d / R;
    return [AGENT_X + R - R * Math.cos(a), TOP_Y + R - R * Math.sin(a)];
  }
  d -= ARC;
  if (d <= ACROSS) return [AGENT_X + R + d, TOP_Y];
  d -= ACROSS;
  if (d <= ARC) {
    const a = d / R;
    return [ENV_X - R + R * Math.sin(a), TOP_Y + R - R * Math.cos(a)];
  }
  d -= ARC;
  return [ENV_X, TOP_Y + R + d];
};

// The lower arrow is the upper one turned half way around the center
const feedbackAt = (s) => {
  const [x, y] = actionAt(s);
  return [520 - x, 180 - y];
};

const trace = (at, amount) => {
  if (amount <= 0) return "";
  let d = "";
  for (let i = 0; i <= STEPS; i++) {
    const [x, y] = at((i / STEPS) * amount);
    d += `${i ? "L" : "M"}${f(x)} ${f(y)}`;
  }
  return d;
};

const dot = (x, y) => `M${f(x)} ${f(y)}h0`;

export default function draw(p, { large }) {
  const t = clamp(p / 0.94) * LAPS;

  // Agent: a rounded tile
  const l = AGENT_X - HALF;
  const r = AGENT_X + HALF;
  const top = MID - HALF;
  const bottom = MID + HALF;
  let guide =
    `M${l + 12} ${top}H${r - 12}Q${r} ${top} ${r} ${top + 12}` +
    `V${bottom - 12}Q${r} ${bottom} ${r - 12} ${bottom}` +
    `H${l + 12}Q${l} ${bottom} ${l} ${bottom - 12}` +
    `V${top + 12}Q${l} ${top} ${l + 12} ${top}Z`;

  // Users: the axes of a small growth chart
  guide += `M${ENV_X - 42} ${top}V${bottom}H${ENV_X + 42}`;

  // New users spread out from the arriving action and settle in their column
  let dots = "";
  let grown = 0;
  for (let k = 0; k < LAPS; k++) {
    for (let j = 0; j <= k; j++) {
      const raw = clamp((t - k - 0.5 - j * 0.06) / 0.3);
      if (raw <= 0) continue;
      const e = ease(raw);
      const homeX = ENV_X + (k - 1) * COLUMN;
      const homeY = FIRST_HEAD_Y - j * ROW;
      const x = ENV_X + (homeX - ENV_X) * e;
      const y = START_Y + (homeY - START_Y) * e;
      dots += dot(x, y);

      // Shoulders open up as each person arrives
      const s = SHOULDER * e;
      guide +=
        `M${f(x - s)} ${f(y + 13)}` +
        `a${f(s)} ${f(s)} 0 0 1 ${f(2 * s)} 0`;
    }
    grown += ease(clamp((t - k - 0.5) / 0.42)) / LAPS;
  }

  // Extra detail: a faint trend line climbing above the columns
  if (large && grown > 0) {
    guide += `M374 101L${f(374 + 66 * grown)} ${f(101 - 61 * grown)}`;
  }

  // The parallelogram on the agent
  let line =
    `M${AGENT_X - 18} ${MID - 8}L${AGENT_X + 18} ${MID - 17}` +
    `V${MID + 8}L${AGENT_X - 18} ${MID + 17}Z`;

  // The first lap draws the loop, with an arrowhead as each half arrives
  const action = clamp(t * 2);
  const feedback = clamp(t * 2 - 1);
  line += trace(actionAt, action) + trace(feedbackAt, feedback);
  if (action === 1) {
    line += `M${ENV_X - 7} 39L${ENV_X} 46L${ENV_X + 7} 39`;
  }
  if (feedback === 1) {
    line += `M${AGENT_X - 7} 141L${AGENT_X} 134L${AGENT_X + 7} 141`;
  }

  // The signal going around the loop
  if (t > 0 && t < LAPS) {
    const phase = (t % 1) * 2;
    const [x, y] = phase < 1 ? actionAt(phase) : feedbackAt(phase - 1);
    dots += dot(x, y);
  }

  return { guide, line, dots };
}
