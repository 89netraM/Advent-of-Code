import { Point, Problem, Solution } from "./models";

declare const canvas: HTMLCanvasElement;
declare const resetButton: HTMLButtonElement;
declare const nextButton: HTMLButtonElement;

canvas.width = canvas.clientWidth;
canvas.height = canvas.clientHeight;
const ctx = canvas.getContext("2d")!;
nextButton.addEventListener("click", next);
resetButton.addEventListener("click", reset);

const savedSolutions = new Set<number>();
let problem: Problem;
let solution: Solution;
let min: Point;
let max: Point;
let size: number;

fetchProblem();

async function fetchProblem() {
  let url = "/api/problems";
  const after = problem?.id ?? localStorage.getItem("wonProblem");
  if (after != null) {
    url += "?after=" + after;
  }
  const response = await fetch(url);
  if (response.status !== 200) {
    if (response.status === 404) {
      alert("No more games");
    } else {
      let message = "Something went wrong";
      try {
        message += ": " + await response.text();
      } catch { }
      alert(message);
    }
    return;
  }
  problem = await response.json();
  solution = Solution.empty();
  min = problem.positions.reduce((a, b) => ({ x: Math.min(a.x, b.x), y: Math.min(a.y, b.y) }));
  max = problem.positions.reduce((a, b) => ({ x: Math.max(a.x, b.x), y: Math.max(a.y, b.y) }));
  size = canvas.width / (Math.min(max.x - min.x, max.y - min.y) + 3);

  render();
  nextButton.disabled = true;
}

async function saveSolution() {
  const id = problem.id;
  if (!Problem.isSolved(problem, solution) || savedSolutions.has(id)) {
    return;
  }

  await fetch(
    `/api/solutions?problem=${problem.id}&user=${getUserId()}`,
    {
      method: "POST",
      headers: {
        "Content-Type": "application/json",
      },
      body: JSON.stringify(solution.paths),
    },
  );
  savedSolutions.add(id);
}

function render() {
  ctx.clearRect(0, 0, canvas.width, canvas.height);
  renderProblem();
  renderSolution();
}

function renderProblem() {
  for (const port of problem.ports) {
    const c = offset(port.portPosition);
    const p = offset(port.position);
    ctx.beginPath();
    ctx.ellipse(c.x, c.y, size / 3, size / 3, 0, 0, 360);
    ctx.fillStyle = "#ffffff";
    ctx.fill();
    ctx.beginPath();
    ctx.moveTo(c.x, c.y);
    ctx.lineTo(p.x, p.y);
    ctx.strokeStyle = "#ffffff";
    ctx.lineWidth = size / 4;
    ctx.stroke();
  }
  for (const position of problem.positions) {
    const c = offset(position);
    ctx.beginPath();
    ctx.ellipse(c.x, c.y, size / 4, size / 4, 0, 0, 360);
    ctx.fillStyle = "#ffffff";
    ctx.fill();
    for (const neighbor of Problem.neighborsOf(problem, position)) {
      const p = offset(neighbor);
      ctx.beginPath();
      ctx.moveTo(c.x, c.y);
      ctx.lineTo(p.x, p.y);
      ctx.strokeStyle = "#ffffff";
      ctx.lineWidth = size / 4;
      ctx.stroke();
    }
  }
}

function renderSolution() {
  const pathColor = "#00cc00";
  for (const path of solution.paths) {
    const s = offset(path[0]);
    ctx.beginPath();
    ctx.ellipse(s.x, s.y, size / 4, size / 4, 0, 0, 360);
    ctx.fillStyle = pathColor;
    ctx.fill();
    if (!Point.equals(s, path.at(-1)!) && problem.ports.some(p => Point.equals(path.at(-1)!, p.portPosition))) {
      const e = offset(path.at(-1)!);
      ctx.beginPath();
      ctx.ellipse(e.x, e.y, size / 4, size / 4, 0, 0, 360);
      ctx.fillStyle = pathColor;
      ctx.fill();
    }

    ctx.beginPath();
    ctx.moveTo(s.x, s.y);
    for (const position of path.slice(1)) {
      const p = offset(position);
      ctx.lineTo(p.x, p.y)
    }
    ctx.strokeStyle = pathColor;
    ctx.lineWidth = size / 6;
    ctx.lineJoin = "round";
    ctx.lineCap = "round";
    ctx.stroke();
  }
}

function offset(from: Point): Point {
  return {
    x: (from.x - min.x + 1.5) * size,
    y: (from.y - min.y + 1.5) * size,
  };
}

function invert(to: Point): Point {
  return {
    x: Math.round(to.x / size + min.x - 1.5),
    y: Math.round(to.y / size + min.y - 1.5),
  };
}

canvas.addEventListener("mousedown", e => interactionStart({ x: e.offsetX, y: e.offsetY }, e));
document.addEventListener("mousemove", e => {
  const bbox = canvas.getBoundingClientRect();
  interactionMove({ x: e.clientX - bbox.left, y: e.clientY - bbox.top }, e);
});
document.addEventListener("mouseup", () => interactionEnd());

let touchId: number | null = null;
canvas.addEventListener("touchstart", e => {
  if (e.touches.length !== 1) {
    return;
  }
  const touch = e.touches.item(0)!;
  touchId = touch.identifier;
  const bbox = canvas.getBoundingClientRect();
  interactionStart({ x: touch.clientX - bbox.left, y: touch.clientY - bbox.top }, e);
});
document.addEventListener("touchmove", e => {
  const touch = [...e.changedTouches].find(t => t.identifier === touchId);
  if (touch == null) {
    return;
  }
  const bbox = canvas.getBoundingClientRect();
  interactionMove({ x: touch.clientX - bbox.left, y: touch.clientY - bbox.top }, e);
});
document.addEventListener("touchend", touchEnd);
document.addEventListener("touchcancel", touchEnd);
function touchEnd(e: TouchEvent) {
  if (![...e.changedTouches].some(t => t.identifier === touchId)) {
    return;
  }
  interactionEnd();
  touchId = null;
}

let interactionPath: Array<Point> | null = null;
function interactionStart(point: Point, e: UIEvent) {
  const position = invert(point);
  const ports = problem.ports.filter(p => Point.equals(position, p.portPosition));
  const paths = solution.paths.filter(p => p.length > 0 && Point.equals(position, p.at(-1)!));
  const reversedPaths = solution.paths.filter(p => p.length > 0 && Point.equals(position, p[0]) && problem.ports.some(port => Point.equals(p.at(-1)!, port.portPosition)));
  if (paths.length === 1) {
    interactionPath = paths[0];
  } else if (reversedPaths.length === 1) {
    interactionPath = reversedPaths[0].reverse();
  } else if (ports.length === 1) {
    interactionPath = [position];
    solution.paths.push(interactionPath);
  } else {
    return;
  }

  e.preventDefault();
  render();
}

function interactionMove(point: Point, e: UIEvent) {
  if (interactionPath == null) {
    return;
  }

  e.preventDefault();

  const position = invert(point);
  if (!Point.areNeighbors(position, interactionPath.at(-1)!)) {
    return;
  }

  if (interactionPath.length > 1 && Point.equals(position, interactionPath.at(-2)!)) {
    interactionPath.pop();
    render();
    return;
  }

  if (solution.paths.flat().some(p => Point.equals(position, p))) {
    return;
  }

  if ([...problem.ports.map(p => p.portPosition), ...problem.positions].some(p => Point.equals(position, p))) {
    interactionPath.push(position);
    render();
    return;
  }
}

function interactionEnd() {
  if (interactionPath?.length === 1) {
    solution.paths.splice(solution.paths.indexOf(interactionPath), 1);
  }
  interactionPath = null;

  render();

  if (!Problem.isSolved(problem, solution)) {
    return;
  }

  saveSolution();
  nextButton.disabled = false;
}

function reset() {
  solution = Solution.empty();
  render();
}

async function next() {
  const wonProblem = problem.id;
  await fetchProblem();
  localStorage.setItem("wonProblem", wonProblem.toString());
}

function getUserId(): string {
  let userId = localStorage.getItem("userId");
  if (userId == null) {
    userId = crypto.randomUUID();
    localStorage.setItem("userId", userId);
  }
  return userId;
}
