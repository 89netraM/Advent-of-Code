using System;
using System.Collections.Generic;
using System.Linq;
using AoC.Library;

namespace AoC.Year2026;

[Day(9)]
public class Day9
{
	[Part(1)]
	public object Part1(string input)
	{
		var map = input.ToMap();
		FillDeducible(map);
		Console.WriteLine(map.ToMapString());
		return CalculatePrintTime(map);
	}

	[Part(2)]
	public object Part2(string input)
	{
		var map = input.ToMap();
		FillDeducible(map);
		CompleteCircuit(map);
		return CalculatePrintTime(map);
	}

	public static void FillDeducible(Dictionary<Vector2, char> map)
	{
		var min = map.Keys.Aggregate((a, b) => a.MinParts(b));
		var max = map.Keys.Aggregate((a, b) => a.MaxParts(b));
		for (var didFill = true; didFill; )
		{
			didFill = false;
			for (var y = min.Y; y <= max.Y; y++)
			{
				for (var x = min.X; x <= max.X; x++)
				{
					var coord = new Vector2(x, y);
					if (map[coord] is not '.')
					{
						continue;
					}
					var up =
						map.TryGetValue(coord + Vector2.Up, out var above)
							? above switch
							{
								'|' or 'F' or '7' => true,
								'-' or 'L' or 'J' or '#' => false,
								_ => null,
							}
						: (bool?)false;
					var down =
						map.TryGetValue(coord + Vector2.Down, out var below)
							? below switch
							{
								'|' or 'L' or 'J' => true,
								'-' or 'F' or '7' or '#' => false,
								_ => null,
							}
						: (bool?)false;
					var left =
						map.TryGetValue(coord + Vector2.Left, out var toTheLeft)
							? toTheLeft switch
							{
								'-' or 'L' or 'F' => true,
								'|' or 'J' or '7' or '#' => false,
								_ => null,
							}
						: (bool?)false;
					var right =
						map.TryGetValue(coord + Vector2.Right, out var toTheRight)
							? toTheRight switch
							{
								'-' or 'J' or '7' => true,
								'|' or 'L' or 'F' or '#' => false,
								_ => null,
							}
						: (bool?)false;
					switch ((up, left, right, down))
					{
						case (true, null or false, null or false, true): // |
						case (null or true, false, false, null or true): // |
							map[coord] = '|';
							didFill = true;
							break;
						case (null or false, true, true, null or false): // -
						case (false, null or true, null or true, false): // -
							map[coord] = '-';
							didFill = true;
							break;
						case (null or false, null or false, true, true): // F
						case (false, false, null or true, null or true): // F
							map[coord] = 'F';
							didFill = true;
							break;
						case (null or false, true, null or false, true): // 7
						case (false, null or true, false, null or true): // 7
							map[coord] = '7';
							didFill = true;
							break;
						case (true, null or false, true, null or false): // L
						case (null or true, false, null or true, false): // L
							map[coord] = 'L';
							didFill = true;
							break;
						case (true, true, null or false, null or false): // J
						case (null or true, null or true, false, false): // J
							map[coord] = 'J';
							didFill = true;
							break;
						default:
							break;
					}
				}
			}
		}
	}

	private static void CompleteCircuit(Dictionary<Vector2, char> map)
	{
		throw new NotImplementedException();
	}

	public static List<HashSet<Vector2>> FindHoles(Dictionary<Vector2, char> map)
	{
		var holes = new List<HashSet<Vector2>>();
		foreach (var (start, t) in map)
		{
			if (t is not '.' || holes.Any(h => h.Contains(start)))
			{
				continue;
			}

			var hole = new HashSet<Vector2>() { start };
			BFS.Search(
				start,
				c => c.NeighborsVonNeumann().Where(n => map.TryGetValue(n, out var c) && c is '.'),
				_ => false,
				out _,
				c => hole.Add(c)
			);
			holes.Add(hole);
		}
		return holes;
	}

	public static HashSet<(Vector2 port, Vector2 position)> FindPorts(Dictionary<Vector2, char> map, HashSet<Vector2> hole)
	{
		var ports = new HashSet<(Vector2, Vector2)>();
		foreach (var position in hole)
		{
			var above = position + Vector2.Up;
			if (map.TryGetValue(above, out var a) && a is '|' or 'F' or '7')
			{
				ports.Add((above, position));
			}
			var below = position + Vector2.Down;
			if (map.TryGetValue(below, out var b) && b is '|' or 'L' or 'J')
			{
				ports.Add((below, position));
			}
			var toTheRight = position + Vector2.Right;
			if (map.TryGetValue(toTheRight, out var r) && r is '-' or '7' or 'J')
			{
				ports.Add((toTheRight, position));
			}
			var toTheLeft = position + Vector2.Left;
			if (map.TryGetValue(toTheLeft, out var l) && l is '-' or 'L' or 'F')
			{
				ports.Add((toTheLeft, position));
			}
		}
		return ports;
	}

	private static long CalculatePrintTime(Dictionary<Vector2, char> map) => map.Sum(kvp =>
			kvp.Value switch
			{
				'|' => 2L,
				'-' => 3L,
				'F' => 5L,
				'7' => 7L,
				'L' => 11L,
				'J' => 13L,
				_ => 0L,
			} * (1L + kvp.Key.Y + kvp.Key.X * 1000L)
		);
}
