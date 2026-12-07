using System;
using System.Diagnostics;
using System.IO;
using System.IO.Compression;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Text.RegularExpressions;
using System.Xml;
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

		using var zip = new ZipArchive(File.OpenWrite(Path.Join(GetDirectory(), "map.ggb")), ZipArchiveMode.Create);
		var entry = zip.CreateEntry("geogebra.xml");
		using var xml = XmlWriter.Create(entry.Open(FileAccess.Write));
		var doc = new XmlDocument();
		var geogebra = doc.CreateElement("geogebra");
		geogebra.SetAttribute("format", "5.0");
		geogebra.SetAttribute("version", "5.4.938.0");
		geogebra.SetAttribute("app", "suite");
		geogebra.SetAttribute("subApp", "graphing");
		geogebra.SetAttribute("platform", "w");
		geogebra.SetAttribute("id", Guid.NewGuid().ToString());
		doc.AppendChild(geogebra);
		var construction = doc.CreateElement("construction");
		construction.SetAttribute("title", "Advent of Code 2026 Day 7 Part 2");
		construction.SetAttribute("author", "Mårten Åsberg");
		construction.SetAttribute("date", "2026-12-07");
		geogebra.AppendChild(construction);
		foreach (var (name, coord) in coordinates)
		{
			var expression = doc.CreateElement("expression");
			expression.SetAttribute("label", name);
			expression.SetAttribute("exp", $"\"{name}\"");
			construction.AppendChild(expression);

			var element = doc.CreateElement("element");
			element.SetAttribute("type", "text");
			element.SetAttribute("label", name);
			construction.AppendChild(element);

			var show = doc.CreateElement("show");
			show.SetAttribute("object", "true");
			show.SetAttribute("label", "true");
			show.SetAttribute("ev", "40");
			element.AppendChild(show);

			var objColor = doc.CreateElement("objColor");
			objColor.SetAttribute("r", "28");
			objColor.SetAttribute("g", "28");
			objColor.SetAttribute("b", "31");
			objColor.SetAttribute("alpha", "0");
			element.AppendChild(objColor);

			var startPoint = doc.CreateElement("startPoint");
			startPoint.SetAttribute("x", coord.X.ToString());
			startPoint.SetAttribute("y", coord.Y.ToString());
			startPoint.SetAttribute("z", "1");
			element.AppendChild(startPoint);
		}
		doc.WriteTo(xml);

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
