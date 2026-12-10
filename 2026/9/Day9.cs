// --- Day 9: Peaceful Parlor ---
// The Elves don't actually need a shipment of anything from this ice cream parlor. They just wanted to stop for ice cream.
// You all head inside and start to order when the staff there politely inform you that their soft serve machine is currently broken. Seeing the look of dismay on the Elves' faces, you sigh and ask for a screwdriver.
// The inside of the machine is a tangled mess of wires. You locate the mainboard and discover that something has damaged most of the traces! The side with all the components seems fine, so you make a quick sketch of the damaged side (your puzzle input).
// The mainboard uses an unusual design; everything is aligned to a grid. Each position on the grid contains one of the following tiles:
// # is an obstruction; no traces can pass through this tile.
// . is a damaged trace. A trace clearly was supposed to be here, but you can't tell what shape it needs to be.
// | is a vertical trace. It connects to the tiles above and below it.
// - is a horizontal trace. It connects to its left and right.
// The last four types of tiles are all corner-shaped traces:
// F connects to the tile below it and the tile to the right.
// 7 connects to the tile below it and the tile to the left.
// L connects to the tile above it and the tile to the right.
// J connects to the tile above it and the tile to the left.
// Every tile on this side of the mainboard is supposed to be either an obstruction or a trace; you just need to figure out what the damaged traces are supposed to be. Fortunately, if you can figure out the traces, the ice cream parlor has a PCB printer you can use to make a replacement mainboard.
// You aren't sure why, but on this side of the mainboard, traces always seem to connect in exactly two directions. (There are no T-shaped junctions, for example.) With that knowledge, you should be able to work out what some of the damaged traces must be!
// For example:
// ...#..
// ......
// F...F.
// L..7..
// ......
// ...#..
// This mainboard has many damaged traces, but there are a few damaged traces that could only possibly be a single shape. For instance, the top left corner must be an F shape, since there is no trace above it or to its left:
// F..#..
// ......
// F...F.
// L..7..
// ......
// ...#..
// Similarly, the damaged trace just left of the topmost obstruction must be a 7 shape, since it can't connect to anything above it, nor can it connect to an obstruction:
// F.7#..
// ......
// F...F.
// L..7..
// ......
// ...#..
// Now, there is enough information to deduce the shape of the trace between those two: it must be a - shape, since there are already two adjacent traces connecting to it:
// F-7#..
// ......
// F...F.
// L..7..
// ......
// ...#..
// Continuing in this way, deduce the shape of as many of the damaged traces as you can. In this example, you would end up with this:
// F-7#F7
// L.....
// F..JF.
// L..7..
// F.....
// L-J#LJ
// The Elves are worried about how long the new mainboard will take to print. Each trace requires a different number of microseconds to print:
// | takes 2 microseconds to print.
// - takes 3 microseconds to print.
// F takes 5 microseconds to print.
// 7 takes 7 microseconds to print.
// L takes 11 microseconds to print.
// J takes 13 microseconds to print.
// However, these are only the base print times; to find the actual print time of a tile, you need to multiply the base print time by the tile's position factor. The position factor starts at 1; it goes up by 1 for each tile between this tile and the top edge of the board, and it goes up by 1000 for each tile between this tile and the left edge of the board.
// So, the print time of a tile in the top-left corner would be multiplied by a position factor of 1 (1 + 0 + 0), whereas the print time of a tile in the bottom-right corner of a board which is 26 tiles tall and 3 tiles wide would be multiplied by a position factor of 2026 (1 + 25 + 2000). (If that bottom-right tile were a J shape, it would take a total of 26338 microseconds (13 * 2026) to print that one trace.)
// You can estimate how long the new mainboard will take to print by adding up the print time of all of the traces you know about so far. (Don't add any time for obstructions or for damaged traces that you can't deduce the shape of.) In the above example, counting the undamaged traces and the traces that you can deduce must be a specific shape, the total print time would be 290521 microseconds.
// This tiny mainboard would take 50104 microseconds to print:
// F-7
// |#|
// L-J
// This larger mainboard has a lot of damaged traces:
// ..........
// .|.F..|...
// ..|....-..
// ...L.F-..J
// L...#...-.
// .....-...|
// ..7#L..|..
// |.........
// ..||..-.-.
// ..........
// After deducing the shapes of as many traces as possible, this resulting mainboard would take 1853455 microseconds to print:
// F7F-.....7
// |||F..|L..
// ..||FJL-..
// ...LJF-..J
// L..7#L..-7
// F..JF-.F7|
// |F7#L..|||
// |||F...JLJ
// ||||..---7
// LJLJL----J
// Deduce the shapes of as many damaged traces as you can on the soft serve machine's mainboard. How many microseconds would it take to print a partially-repaired mainboard with as many traces as you can deduce?
// To begin, get your puzzle input.
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text.RegularExpressions;
using AoC.Library;
using RegExtract;
using static AoC.Library.Functional;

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

	private static void FillDeducible(Dictionary<Vector2, char> map)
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

	private void CompleteCircuit(Dictionary<Vector2, char> map)
	{
		throw new NotImplementedException();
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
