using AoC.Library;

namespace AoC.Year2026;

[Day(2)]
public class Day2
{
	[Part(1)]
	public object Part1(string input)
	{
		const string pattern = "roygbv";
		var position = 0L;
		var distance = 0L;
		foreach (var c in input.Trim())
		{
			var next = pattern.IndexOf(c);
			if (next <= position) { next += pattern.Length; }
			distance += next - position;
			position = next % pattern.Length;
		}
		return distance;
	}

	[Part(2)]
	public object Part2(string input)
	{
		const string pattern = "roygbv";
		var instructions = input.ToCounter();
		var position = 0L;
		var distance = 0L;
		for (var i = 0; i < input.Length; i++)
		{
			for (var offset = 0L; offset < pattern.Length; offset++)
			{
				var c = pattern[(int)MathM.Mod(position - offset, pattern.Length)];
				if (instructions.TryGetValue(c, out var count) && count > 0)
				{
					var next = pattern.IndexOf(c);
					if (next <= position) { next += pattern.Length; }
					distance += next - position;
					position = next % pattern.Length;
					instructions[c] = count - 1;
					break;
				}
			}
		}
		return distance;
	}
}
