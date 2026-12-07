using System;
using System.Collections.Generic;
using System.Linq;
using System.Text.RegularExpressions;
using AoC.Library;
using static AoC.Library.Functional;
using RegExtract;
using System.Diagnostics;

namespace AoC.Year2026;

[Day(7)]
public partial class Day7
{
	private ILookup<string, Instruction> map;
	
	[Part(1)]
	public object Part1(string input)
	{
		map = input.Lines()
			.Extract<(string, string)>(@"^(.+?) is (.+)$")
			.SelectMany(p => Parse(p.Item1, p.Item2))
			.ToLookup(p => p.Item1, p => p.Item2);
		FindMemo ??= Memoize<string, Vector2?>(Find);
		return FindMemo("SHOVEL");
	}

	[Part(2)]
	public object Part2(string input)
	{
		map = input.Lines()
			.Extract<(string, string)>(@"^(.+?) is (.+)$")
			.SelectMany(p => Parse(p.Item1, p.Item2))
			.ToLookup(p => p.Item1, p => p.Item2);
		FindMemo ??= Memoize<string, Vector2?>(Find);
		var coordinates = map.Select(k => (Id(k), FindMemo(k.Key))).Where(p => p.Item2.HasValue).ToDictionary(p => p.Item1, p => p.Item2.Value);
		var exists = coordinates.Values.ToHashSet();
		var longest = (0L, exists.First());
		exists.Count.Dump();
		foreach (var coord in exists)
		{
			var nw = CheckLength(exists, coord, Vector2.Up + Vector2.Left);
			var ne = CheckLength(exists, coord, Vector2.Up + Vector2.Right);
			var sw = CheckLength(exists, coord, Vector2.Down + Vector2.Left);
			var se = CheckLength(exists, coord, Vector2.Down + Vector2.Right);
			var length = long.Min(nw, long.Min(ne, long.Min(sw, se)));
			if (length > longest.Item1)
			{
				longest = (length, coord);
			}
		}
		return longest.Item2;
	}

	private static long CheckLength(IReadOnlySet<Vector2> exits, Vector2 from, Vector2 dir)
	{
		var l = 1L;
		for (; exits.Contains(from + dir * l); l++);
		return l - 1L;
	}

	private Func<string, Vector2?> FindMemo;

	private Vector2? Find(string target)
	{
		var instructions = map[target].ToArray();
		if (instructions is [])
		{
			return null;
		}
		var instruction = instructions.Any(i => i is Instruction.At) ? instructions.First(i => i is Instruction.At) : instructions.First();
		if (instruction is Instruction.At(var location))
		{
			return location;
		}
		else if (instruction is Instruction.From(var diff, var origin))
		{
			return FindMemo(origin) is Vector2 o ? o + diff : null;
		}
		else if (instruction is Instruction.Between(var a, var b))
		{
			return FindMemo(a) is Vector2 aa && FindMemo(b) is Vector2 bb ? (aa + bb) / 2 : null;
		}

		throw new UnreachableException($"Unknown instruction: {instruction}");
	}

	private static IEnumerable<(string, Instruction)> Parse(string target, string input)
	{
		if (At.Match(input) is { Success: true, Groups: var g})
		{
			return [(target, new Instruction.At(new(long.Parse(g[1].ValueSpan), long.Parse(g[2].ValueSpan))))];
		}
		else if (From.Match(input) is { Success: true, Groups: var groups})
		{
			var diff = new Vector2(long.Parse(groups[1].ValueSpan), long.Parse(groups[2].ValueSpan));
			return [
				(target, new Instruction.From(diff, groups[3].Value)),
				// (groups[3].Value, new Instruction.From(-diff, target)),
			];
		}
		else if (Between.Match(input) is { Success: true, Groups: var gs})
		{
			return [(target, new Instruction.Between(gs[1].Value, gs[2].Value))];
		}
		
		throw new UnreachableException($"Matched no instruction: {input}");
	}

	[GeneratedRegex(@"^at (\d+),(\d+)$")]
	private static partial Regex At { get; }

	[GeneratedRegex(@"^(?:([+-]\d+),([+-]\d+)) from (.*?)$")]
	private static partial Regex From { get; }

	[GeneratedRegex(@"^between (.*?) and (.*?)$")]
	private static partial Regex Between { get; }

	public union Instruction(Instruction.At, Instruction.From, Instruction.Between)
	{
		public record At(Vector2 Location);
		public record From(Vector2 Diff, string Origin);
		public record Between(string A, string B);
	}
}
