using System;
using System.Collections.Generic;
using System.Data;
using System.Linq;
using AoC.Library;

namespace AoC.Year2026;

#nullable enable

[Day(4)]
public class Day4
{
	private static readonly ReadOnlyMemory<char> colors = "roygbv".AsMemory();

	[Part(1)]
	public object Part1(string input) =>
		input.Lines()
			.AsParallel()
			.Select(GetShortestPatternLengthFor)
			.Sum();

	[Part(2)]
	public object Part2(string input) => GetShortestPatternLengthFor(string.Concat(input.Lines()));

	private static long GetShortestPatternLengthFor(string barcode) =>
		GetShortestPatternFor(barcode).Length;

	private static string GetShortestPatternFor(string barcode)
	{
		var last = barcode.LastIndexOfAny(colors.Span);
		if (last is -1)
		{
			return colors.Span[0].ToString();
		}
		var buildingPattern = barcode[..(last + 1)];
		var minimumPatternLength = buildingPattern.Distinct().Count(c => c is not '?');
		return BuildPatterns(buildingPattern, minimumPatternLength)
			.Select(FitToBarcode(barcode))
			.First(p => p is not null)!;
	}

	private static IEnumerable<string> BuildPatterns(string buildingPattern, int minimumPatternLength)
	{
		for (var length = minimumPatternLength; length <= buildingPattern.Length; length++)
		{
			yield return buildingPattern[..length];
		}
	}

	private static Func<string, string?> FitToBarcode(string barcode) =>
		pattern =>
		{
			Span<char> p = pattern.ToArray();
			for (var i = p.Length; i < barcode.Length; i += p.Length)
			{
				var length = int.Min(barcode.Length - i, p.Length);
				for (var j = 0; j < length; j++)
				{
					if (barcode[i + j] is '?')
					{
						continue;
					}
					else if (p[j] is '?')
					{
						p[j] = barcode[i + j];
					}
					else if (p[j] != barcode[i + j])
					{
						return null;
					}
				}
			}
			return p.ToString();
		};
}
