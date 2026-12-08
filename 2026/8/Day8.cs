using System.Linq;
using AoC.Library;

namespace AoC.Year2026;

[Day(8)]
public class Day8
{
	[Part(1)]
	public object Part1(string input)
	{
		var (seed, start, length) = Parse(input);
		var word = seed.ToList();
		for (var i = 0; word.Count < start + length; i++)
		{
			for (var j = i + i; j >= i; j--)
			{
				word.Add(word[j]);
			}
		}
		return new string([.. word.Skip((int)start - 1).Take((int)length)]);
	}

	[Part(2)]
	public object Part2(string input)
	{
		var (seed, start, length) = Parse(input);
		start += 100000000000000L;
		return null;
	}

	private static (string, long, long) Parse(string input)
	{
		var lines = input.Lines();
		return (
			lines[0][6..],
			long.Parse(lines[1][16..]),
			long.Parse(lines[2][17..])
		);
	}
	
	// "Chunk index"
	// abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
	// 00000122333444455555666666777777788888888999999999AAAAAAAAAABBBBBBBBBBB
	// Sum of all number up to n
	// s = ½n * (n + 1)
	// s / (n + 1) = n / 2
	// 2s / (n + 1) = n
	// 2s = n * (n + 1)
	// 2s = n² + n
	// 0 = n² + n - 2s
	// PQ formeln!
	// n = (-1 ± √(1 + 8s)) / 2
	// chunkIndex(i) = (√(1 + 8 * i) - 1) / 2
	private static long ChunkIndex(long i) => (long)((double.Sqrt(1.0d + 8.0d * i) + 1.0d) / 2.0d);
}
// Origin of pass password word characters
// abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
//    ^          ^                                                   ^    
// abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
//     ^          ^                                                 ^     
// abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
//  ^     ^        ^                                               ^      

// Origin
// 00000122333444455555666666777777788888888999999999AAAAAAAAAABBBBBBBBBBB
// abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
//      000000210032210333221 (and the rest...)
