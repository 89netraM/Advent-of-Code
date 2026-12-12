import { Point } from "./Point";
import type { Port } from "./Port";
import type { Solution } from "./Solution";

export interface Problem {
  readonly id: number;
  readonly size: number;
  readonly positions: ReadonlyArray<Point>;
  readonly ports: ReadonlyArray<Port>;
}

export const Problem = {
  *neighborsOf(problem: Problem, point: Point): Generator<Point> {
    for (const other of problem.ports) {
      if (Point.equals(point, other.position)) {
        yield other.position;
      }
    }
    for (const other of problem.positions) {
      if (Point.areNeighbors(point, other)) {
        yield other;
      }
    }
  },
  isSolved(problem: Problem, solution: Solution): boolean {
    const unoccupiedPositions = new Set<string>(problem.positions.map(Point.toString));
    const unoccupiedPorts = new Set<string>(problem.ports.map(p => Point.toString(p.portPosition)));
    for (const path of solution.paths) {
      for (const position of path) {
        unoccupiedPositions.delete(Point.toString(position));
        unoccupiedPorts.delete(Point.toString(position));
      }
    }
    return unoccupiedPositions.size === 0 && unoccupiedPorts.size === 0;
  }
}
