using System;
using System.Collections.Generic;
using System.Data;
using System.Diagnostics.CodeAnalysis;
using System.Linq;
using AoC.Library;

namespace AoC.Year2026;

[Day(4)]
public class Day4
{
	private static readonly ReadOnlyMemory<char> colors = "roygbv".AsMemory();

	[Part(1)]
	public object Part1(string input) =>
		input.Lines()
			.AsParallel()
			.Select(Mend)
			.Sum();

	private static long Mend(string barcode) =>
		GetShortestPatternFor(barcode).Length;

	private static string GetShortestPatternFor(string barcode)
	{
		var first = barcode.IndexOfAny(colors.Span);
		var last = barcode.LastIndexOfAny(colors.Span);
		if (first is -1)
		{
			return colors.Span[0].ToString();
		}
		var buildingPattern = barcode[first..(last + 1)];
		var minimumPatternLength = buildingPattern.Distinct().Count(c => c is not '?');
		return BuildPatterns(buildingPattern, minimumPatternLength)
			.First(FitsBarcode(barcode));
	}

	private static IEnumerable<string> BuildPatterns(string buildingPattern, int minimumPatternLength)
	{
		for (var length = minimumPatternLength; length <= buildingPattern.Length; length++)
		for (var i = 0; i <= buildingPattern.Length - length; i++)
		{
			var source = buildingPattern.Substring(i, length);
			foreach (var filled in Fill(source))
			foreach (var rotated in Rotate(filled))
			{
				yield return rotated;
			}
		}
	}

	private static IEnumerable<string> Fill(string source) => Fill([.. source]);

	private static IEnumerable<string> Fill(char[] source)
	{
		var first = source.IndexOf('?');
		if (first is -1)
		{
			yield return string.Concat(source);
			yield break;
		}

		for (var i = 0; i < colors.Length; i++)
		{
			source[first] = colors.Span[i];
			foreach (var result in Fill(source))
			{
				yield return result;
			}
		}
		source[first] = '?';
	}

	private static IEnumerable<string> Rotate(string source)
	{
		for (var i = 0; i < source.Length; i++)
		{
			yield return source;
			source = source[^1] + source[..^1];
		}
	}

	private static Func<string, bool> FitsBarcode(string barcode) =>
		pattern =>
		{
			for (var i = 0; i < barcode.Length; i += pattern.Length)
			{
				var length = int.Min(barcode.Length - i, pattern.Length);
				var section = barcode.AsSpan()[i..(i + length)];
				if (!section.SequenceEqual(pattern.AsSpan()[..length], QuestionaryEqualityComparer.Default))
				{
					return false;
				}
			}
			return true;
		};

	[Part(2)]
	public object Part2(string input) => Mend(string.Concat(input.Lines()));

	public class QuestionaryEqualityComparer : IEqualityComparer<char>
	{
		public static IEqualityComparer<char> Default { get; } = new QuestionaryEqualityComparer();
		
		public bool Equals(char x, char y) => x is '?' || y is '?' || x == y;

		public int GetHashCode([DisallowNull] char obj) => obj.GetHashCode();
	}
}
