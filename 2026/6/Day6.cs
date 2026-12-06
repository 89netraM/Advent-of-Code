using System;
using System.Collections.Generic;
using System.Linq;
using AoC.Library;
using RegExtract;
using static AoC.Library.Functional;

namespace AoC.Year2026;

[Day(6)]
public class Day6
{
	[Part(1)]
	public object Part1(string input)
	{
		var lights = Parse(input);
		while (lights.Count > 1L)
		{
			var edgeLights = lights.Where(l => l.Value.Count < 4).Select(l => l.Key).ToArray();
			foreach (var edgeLight in edgeLights)
			{
				lights.Remove(edgeLight);
			}
			foreach (var connections in lights.Values)
			{
				connections.ExceptWith(edgeLights);
			}
		}
		return lights.Keys.Single();
	}

	[Part(2)]
	public object Part2(string input)
	{
		var lights = Parse(input);
		var target = 2026L;
		var coordinates = new Dictionary<long, Vector2>
		{
			[1L] = new(47, 30),
			[2L] = new(29, 59),
			[3L] = new(56, 35),
		};
		var corners = lights
			.Where(kvp => kvp.Value.Count is 2)
			.Select(kvp => FindTopLeft(lights, coordinates, kvp.Key))
			.OfType<(
				KeyValuePair<long, Vector2> topLeft,
				KeyValuePair<long, Vector2> topRight,
				KeyValuePair<long, Vector2> bottomLeft
			)>()
			.Single();
		coordinates[corners.topLeft.Key] = corners.topLeft.Value;
		coordinates[corners.topRight.Key] = corners.topRight.Value;
		coordinates[corners.bottomLeft.Key] = corners.bottomLeft.Value;

		BFS.Search(corners.topLeft.Key, c => lights[c], c => c == corners.topRight.Key, out var topEdge);
		var coord = corners.topLeft.Value;
		foreach (var light in topEdge)
		{
			coord += Vector2.Right;
			coordinates[light] = coord;
		}

		BFS.Search(
			corners.topLeft.Key,
			c => lights[c],
			_ => false,
			out _,
			c =>
			{
				if (coordinates.ContainsKey(c))
				{
					return;
				}
				coordinates[c] =
					Vector2.Down
					+ lights[c]
						.SelectWhere(l => coordinates.TryGetValue(l, out var c) ? c : (Vector2?)null)
						.MinBy(c => c.Y);
			}
		);

		return coordinates.TryGetValue(target, out var c) ? c : null;
	}

	[Part(3)]
	public object Part3(string input)
	{
		var lights = Parse(input);
		var target = 2026L;
		var coordinates = new Dictionary<long, Vector2>
		{
			[1L] = new(47, 30),
			[2L] = new(29, 59),
			[3L] = new(56, 35),
		};

		BFS.Search(1L, c => lights[c], c => c == target, out var onePath);
		var oneRing = coordinates[1L]
			.NeighborsVonNeumann(onePath.Count())
			.Where(n => coordinates[1L].ManhattanDistance(n) == onePath.Count())
			.ToHashSet();
		BFS.Search(2L, c => lights[c], c => c == target, out var twoPath);
		var twoRing = coordinates[2L]
			.NeighborsVonNeumann(twoPath.Count())
			.Where(n => coordinates[2L].ManhattanDistance(n) == twoPath.Count())
			.ToHashSet();
		BFS.Search(3L, c => lights[c], c => c == target, out var threePath);
		var threeRing = coordinates[3L]
			.NeighborsVonNeumann(threePath.Count())
			.Where(n => coordinates[3L].ManhattanDistance(n) == threePath.Count())
			.ToHashSet();

		var min = oneRing.Concat(twoRing.Concat(threeRing)).Aggregate((a, b) => a.MinParts(b));
		var max = oneRing.Concat(twoRing.Concat(threeRing)).Aggregate((a, b) => a.MaxParts(b));
		for (var y = min.Y; y <= max.Y; y++)
		{
			Console.Write("\e[40m");
			for (var x = min.X; x <= max.X; x++)
			{
				var coord = new Vector2(x, y);
				if (coord == coordinates[1L])
				{
					Console.Write("\e[31m11");
				}
				else if (coord == coordinates[2L])
				{
					Console.Write("\e[32m22");
				}
				else if (coord == coordinates[3L])
				{
					Console.Write("\e[97m33");
				}
				else if (oneRing.Contains(coord) && twoRing.Contains(coord) && threeRing.Contains(coord))
				{
					Console.Write("\e[6m\e[33mXX\e[25m");
				}
				else if (oneRing.Contains(coord) && twoRing.Contains(coord))
				{
					Console.Write("\e[31mA\e[32mB");
				}
				else if (twoRing.Contains(coord) && threeRing.Contains(coord))
				{
					Console.Write("\e[32mB\e[97mC");
				}
				else if (oneRing.Contains(coord) && threeRing.Contains(coord))
				{
					Console.Write("\e[31mA\e[97mC");
				}
				else if (oneRing.Contains(coord))
				{
					Console.Write("\e[31mAA");
				}
				else if (twoRing.Contains(coord))
				{
					Console.Write("\e[32mBB");
				}
				else if (threeRing.Contains(coord))
				{
					Console.Write("\e[97mCC");
				}
				else
				{
					Console.Write("  ");
				}
			}
			Console.WriteLine("\e[0m");
		}

		return null;
	}

	private static Dictionary<long, HashSet<long>> Parse(string input)
	{
		var lights = input
			.Lines()
			.Extract<(long, string)>(@"(\d+)-(\d+(?:,\d+)*)")
			.ToDictionary(p => p.Item1, p => p.Item2.Split(',').Select(long.Parse).ToHashSet());
		foreach (var light in lights.Keys.ToArray())
		{
			var connectedLights = lights[light];
			foreach (var connectedLight in connectedLights)
			{
				if (!lights.TryGetValue(connectedLight, out var connectedConnectedLights))
				{
					lights[connectedLight] = connectedConnectedLights = [];
				}
				connectedConnectedLights.Add(light);
			}
		}
		return lights;
	}

	private static (
		KeyValuePair<long, Vector2> topLeft,
		KeyValuePair<long, Vector2> topRight,
		KeyValuePair<long, Vector2> bottomLeft
	)? FindTopLeft(
		IReadOnlyDictionary<long, HashSet<long>> lights,
		IReadOnlyDictionary<long, Vector2> coordinates,
		long middleCorner
	)
	{
		var otherCorners = new List<long>(2);
		var edgesFromMiddleCorner = new List<HashSet<long>>(2);
		BFS.SearchWithPath(
			middleCorner,
			c => lights[c],
			_ => edgesFromMiddleCorner.Count is 2,
			out _,
			path =>
			{
				if (lights[path.Last()].Count is 2)
				{
					otherCorners.Add(path.Last());
					edgesFromMiddleCorner.Add([middleCorner, .. path]);
				}
			}
		);

		var internalCoordinates = coordinates.Keys.ToDictionary(Id, FindInternalCoordinates);
		var offsetsRight = internalCoordinates.Values.Zip(coordinates.Values, (i, c) => c - i).ToArray();
		if (offsetsRight.All(o => o == offsetsRight[0]))
		{
			return (
				new(middleCorner, offsetsRight[0]),
				new(otherCorners[0], offsetsRight[0] + Vector2.Right * edgesFromMiddleCorner[0].Count),
				new(otherCorners[1], offsetsRight[0] + Vector2.Down * edgesFromMiddleCorner[1].Count)
			);
		}
		var offsetsBottom = internalCoordinates
			.Values.Zip(coordinates.Values, (i, c) => c - new Vector2(i.Y, i.X))
			.ToArray();
		if (offsetsBottom.All(o => o == offsetsBottom[0]))
		{
			return (
				new(middleCorner, offsetsBottom[0]),
				new(otherCorners[1], offsetsBottom[0] + Vector2.Right * edgesFromMiddleCorner[1].Count),
				new(otherCorners[0], offsetsBottom[0] + Vector2.Down * edgesFromMiddleCorner[0].Count)
			);
		}

		return null;

		Vector2 FindInternalCoordinates(long light)
		{
			var offset = edgesFromMiddleCorner.Select(e => e.Contains(light) ? 0L : (long?)null).ToArray();
			BFS.SearchWithPath(
				light,
				c => lights[c],
				_ => offset.All(o => o is not null),
				out _,
				path =>
				{
					for (var i = 0; i < edgesFromMiddleCorner.Count; i++)
					{
						if (offset[i] is null && edgesFromMiddleCorner[i].Contains(path.Last()))
						{
							offset[i] = path.Count();
							return;
						}
					}
				}
			);
			return new(offset[1].Value, offset[0].Value);
		}
	}
}
