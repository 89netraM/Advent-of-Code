using System;
using System.Text.RegularExpressions;
using AoC.Library;

namespace AoC.Year2026;

[Day(11)]
public partial class Day11
{
	[GeneratedRegex(@"^acc = (?<a>acc|-?\d+) (?<op>\+|-) (?<b>acc|-?\d+)(?<condition> if acc (?<condop><|>) (?<condval>-?\d+))?$")]
	private static partial Regex InstructionPattern { get; }

	[Part(1)]
	public object Part1(string input)
	{
		var acc = 2026L;
		foreach (var line in input.Lines())
		{
			var match = InstructionPattern.Match(line);
			if (!match.Success)
			{
				throw new Exception($"Line \"{line}\" did not match!");
			}
			if (match.Groups["condition"].Success)
			{
				var val = long.Parse(match.Groups["condval"].ValueSpan);
				if (match.Groups["condop"].ValueSpan is "<")
				{
					if (!(acc < val))
					{
						continue;
					}
				}
				else
				{
					if (!(acc > val))
					{
						continue;
					}
				}
			}
			var a = long.TryParse(match.Groups["a"].ValueSpan, out var aa) ? aa : acc;
			var b = long.TryParse(match.Groups["b"].ValueSpan, out var bb) ? bb : acc;
			acc = match.Groups["op"].ValueSpan switch
			{
				"+" => a + b,
				"-" => a - b,
				_ => throw new Exception("Unknown op"),
			};
		}
		return acc;
	}

	[Part(2)]
	public object Part2(string input)
	{
		return null;
	}
}
