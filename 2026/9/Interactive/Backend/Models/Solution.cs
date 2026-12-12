using System.Collections.Generic;

namespace AoC.Year2026.Day9Backend.Models;

public class Solution
{
	public int Id { get; init; }
	public required Problem Problem { get; init; }
	public required string User { get; init; }
	public required List<HashSet<Point>> Paths { get; set; }
}
