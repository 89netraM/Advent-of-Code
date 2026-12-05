using System;
using System.Collections.Generic;
using System.Linq;
using AoC.Library;

namespace AoC.Year2026;

[Day(5)]
public class Day5
{
	[Part(1)]
	public object Part1(string input)
	{
		var buttons = Parse(input).ToArray();
		var sum = 0L;
		BFS.SearchWithPath<long, long>(
			0L,
			(length, c) => length >= 3 ? [] : buttons.Select(b => (length + 1L, b.Apply(c), 1L)),
			_ => false,
			out _,
			p => sum += p.Last().Item2
		);
		return sum;
	}

	[Part(2)]
	public object Part2(string input)
	{
		var buttons = Parse(input).ToArray();
		var sum = 0L;
		BFS.Search(
			0L,
			c => buttons.Select(b => b.ApplySafe(c)),
			_ => false,
			out _,
			c => sum += c
		);
		return sum;
	}

	private static IEnumerable<Button> Parse(string input) =>
		input.Words()
			.Select(w => w switch
			{
				['[', char d, ']'] => (Button)new Button.Digit(d - '0'),
				['[', '*', char d, ']'] => new Button.Multiply(d - '0'),
				['[', '/', char d, ']'] => new Button.Divide(d - '0'),
				['[', char from, '-', '>', char to, ']'] => new Button.Transform(from, to),
				"[oct]" => new Button.Oct(),
				"[bksp]" => new Button.Backspace(),
				_ => throw new FormatException($"Unknown button format \"{w}\"."),
			});

	public closed record Button
	{
		public long ApplySafe(long input)
		{
			var next = Apply(input);
			return next < 10000L ? next : input;
		}

		public abstract long Apply(long input);

		public record Digit(long Value) : Button
		{
			public override long Apply(long input) =>
				input * 10 + Value;
		}

		public record Multiply(long Value) : Button
		{
			public override long Apply(long input) =>
				input * Value;
		}

		public record Divide(long Value) : Button
		{
			public override long Apply(long input) =>
				input / Value;
		}

		public record Transform(char From, char To) : Button
		{
			public override long Apply(long input) =>
				long.Parse(input.ToString().Replace(From, To));
		}

		public record Oct : Button
		{
			public override long Apply(long input) =>
				long.Parse(Convert.ToString(input, 8));
		}

		public record Backspace : Button
		{
			public override long Apply(long input) =>
				input / 10;
		}
	}
}
