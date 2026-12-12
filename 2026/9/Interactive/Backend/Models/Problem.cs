using System.Collections.Generic;

namespace AoC.Year2026.Day9Backend.Models;

public class Problem
{
	public int Id { get; init; }
	public required List<Solution> Solutions { get; init; }
	public required int Size { get; init; }
	public required HashSet<Point> Positions { get; init; }
	public required HashSet<Port> Ports { get; init; }
}
