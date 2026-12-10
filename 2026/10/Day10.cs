using System;
using System.Collections.Generic;
using System.Linq;
using AoC.Library;

namespace AoC.Year2026;

[Day(10)]
public class Day10
{
	[Part(1)]
	public object Part1(string input) =>
		input
			.Paragraphs()
			.Select(input =>
			{
				var map = input.ToMap();
				return map.Where(kvp => kvp.Value is '@')
					.Select(kvp =>
					{
						BFS.Search(
							kvp.Key,
							c => c.NeighborsVonNeumann().Where(n => map[n] is '.' or 'S'),
							c => map[c] is 'S',
							out var path
						);
						return (long)path.Count();
					})
					.Sum();
			})
			.Product();

	[Part(2)]
	public object Part2(string input) =>
		input
			.Paragraphs()
			.Select(input =>
			{
				var map = input.ToMap();
				BFS.Search<Vector2[]>(
					map.Where(kvp => kvp.Value is '@').Select(kvp => kvp.Key).ToArray(),
					cs => Vector2.Zero
						.NeighborsVonNeumann()
						.Select(d => cs.Select(c => map[c + d] is '.' or 'S' ? c + d : c).ToArray())
						.Where(ns => !ns.SequenceEqual(cs)),
					cs => cs.All(c => map[c] is 'S'),
					out IEnumerable<Vector2[]> path,
					nodeComparer: SequenceEqualityComparer.Default
				);
				return (long)path.Count();
			})
			.Product();

	public class SequenceEqualityComparer : IEqualityComparer<Vector2[]>
	{
		public static IEqualityComparer<Vector2[]> Default { get; } = new SequenceEqualityComparer();

		public bool Equals(Vector2[] a, Vector2[] b) => a.SequenceEqual(b);

		public int GetHashCode(Vector2[] seq)
		{
			var hashCode = new HashCode();
			foreach (var e in seq)
			{
				hashCode.Add(e);
			}
			return hashCode.ToHashCode();
		}
	}
}
