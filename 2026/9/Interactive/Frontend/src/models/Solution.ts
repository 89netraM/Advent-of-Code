import type { Point } from "./Point";

export interface Solution {
  paths: Array<Array<Point>>;
}

export const Solution = {
  empty(): Solution {
    return { paths: [] };
  }
};
