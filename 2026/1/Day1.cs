using System.Linq;
using AoC.Library;

namespace AoC.Year2026;

[Day(1)]
public class Day1
{
	[Part(1)]
	public long Part1(string input) =>
		input.Lines()
			.Select(long.Parse)
			.GroupBy(i => i)
			.OrderByDescending(g => g.Count())
			.Take(3)
			.Product(g => g.Key);

	[Part(2)]
	public long Part2(string input) =>
		input.Lines()
			.Select(long.Parse)
			.GroupBy(i => i)
			.OrderBy(g => g.Count())
			.Take(3)
			.Product(g => g.Key);
}
