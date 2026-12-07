using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Text.RegularExpressions;
using AoC.Library;
using RegExtract;
using static AoC.Library.Functional;

namespace AoC.Year2026;

[Day(7)]
public partial class Day7
{
	private ILookup<string, Instruction> map;

	[Part(1)]
	public object Part1(string input)
	{
		map = input
			.Lines()
			.Extract<(string, string)>(@"^(.+?) is (.+)$")
			.ToLookup(p => p.Item1, p => Parse(p.Item2));
		FindMemo ??= Memoize<string, Vector2?>(Find);
		return FindMemo("SHOVEL");
	}

	[Part(2)]
	public object Part2(string input)
	{
		map = input
			.Lines()
			.Extract<(string, string)>(@"^(.+?) is (.+)$")
			.ToLookup(p => p.Item1, p => Parse(p.Item2));
		FindMemo ??= Memoize<string, Vector2?>(Find);
		var coordinates = map.Select(k => (k.Key, FindMemo(k.Key)))
			.Where(p => p.Item2.HasValue)
			.ToDictionary(p => p.Key, p => p.Item2.Value);

		using var plot = new ScottPlot.Plot();
		var min = coordinates["SHOVEL"];
		var max = coordinates["SHOVEL"];
		foreach (var (name, coord) in coordinates)
		{
			var text = plot.Add.Text(name, coord.X, coord.Y);
			text.Alignment = ScottPlot.Alignment.MiddleCenter;
			min = min.MinParts(coord);
			max = max.MaxParts(coord);
		}
		var width = max.X - min.X;
		var height = max.Y - min.Y;
		var (widthScale, heightScale) = width < height ? (width / (double)height, 1.0) : (1.0, height / (double)width);
		const double maxSize = 1080;
		plot.Save(Path.Join(GetDirectory(), "map.svg"), (int)(maxSize * widthScale), (int)(maxSize * heightScale));

		return null;
	}

	private static string GetDirectory([CallerFilePath] string path = null) => Path.GetDirectoryName(path);

	private Func<string, Vector2?> FindMemo;

	private Vector2? Find(string target)
	{
		var instructions = map[target].ToArray();
		if (instructions is [])
		{
			return null;
		}
		if (instructions.FirstOrDefault(i => i is Instruction.At) is Instruction.At(var location))
		{
			return location;
		}
		return instructions
			.Select(instruction =>
			{
				if (instruction is Instruction.At(var location))
				{
					return (Vector2?)location;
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
			})
			.FirstOrDefault();
	}

	private static Instruction Parse(string input)
	{
		if (At.Match(input) is { Success: true, Groups: var g })
		{
			return new Instruction.At(new(long.Parse(g[1].ValueSpan), long.Parse(g[2].ValueSpan)));
		}
		else if (From.Match(input) is { Success: true, Groups: var groups })
		{
			var diff = new Vector2(long.Parse(groups[1].ValueSpan), long.Parse(groups[2].ValueSpan));
			return new Instruction.From(diff, groups[3].Value);
		}
		else if (Between.Match(input) is { Success: true, Groups: var gs })
		{
			return new Instruction.Between(gs[1].Value, gs[2].Value);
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
