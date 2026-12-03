using System.Linq;
using AoC.Library;

namespace AoC.Year2026;

[Day(3)]
public class Day3
{
	[Part(1)]
	public object Part1(string input)
	{
		var map = input.ToMap();
		var trees = map.Where(kvp => kvp.Value is '#').Select(kvp => kvp.Key).ToHashSet();
		var maxTree = trees.Aggregate(Vector2.Zero, (a, t) => a.MaxParts(t));
		var max = long.Max(maxTree.X, maxTree.Y);
		var squares = 0L;
		foreach (var tree in trees)
		{
			for (var offset = 1; offset <= max - long.Max(tree.X, tree.Y); offset++)
			{
				if (trees.Contains(new(tree.X + offset, tree.Y + offset)) && trees.Contains(new(tree.X, tree.Y + offset)) && trees.Contains(new(tree.X + offset, tree.Y)))
				{
					squares++;
				}
			}
		}
		return squares;
	}

	[Part(2)]
	public object Part2(string input)
	{
		var map = input.ToMap();
		var trees = map.Where(kvp => kvp.Value is '#').Select(kvp => kvp.Key).ToHashSet();
		var maxTree = trees.Aggregate(Vector2.Zero, (a, t) => a.MaxParts(t));
		var max = long.Max(maxTree.X, maxTree.Y);
		var squares = 0L;
		foreach (var tree in trees)
		{
			foreach (var treeA in trees)
			{
				if (treeA.X <= tree.X || treeA.Y < tree.Y)
				{
					continue;
				}

				var diffA = treeA - tree;
				var diffB = new Vector2(-diffA.Y, diffA.X);
				var treeB = tree + diffB;
				if (!trees.Contains(treeB))
				{
					continue;
				}
				var diffC = diffA + diffB;
				var treeC = tree + diffC;
				if (!trees.Contains(treeC))
				{
					continue;
				}
				squares++;
			}
		}
		return squares;
	}
}
