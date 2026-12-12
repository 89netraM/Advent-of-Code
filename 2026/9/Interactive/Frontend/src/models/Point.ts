export interface Point {
  readonly x: number;
  readonly y: number;
}

export const Point = {
  equals(a: Point, b: Point): boolean {
    return a.x === b.x && a.y === b.y;
  },
  areNeighbors(a: Point, b: Point): boolean {
    return (a.x === b.x && Math.abs(a.y - b.y) === 1) || (a.y === b.y && Math.abs(a.x - b.x) === 1);
  },
  toString(p: Point): string {
    return `(${p.x},${p.y})`;
  },
};
