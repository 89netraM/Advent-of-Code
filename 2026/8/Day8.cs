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
		return new string([.. word.Skip((int)start).Take((int)length)]);
	}

	[Part(2)]
	public object Part2(string input)
	{
		var (seed, start, length) = Parse(input);
		start += 100000000000000L;
		return string.Create<(string seed, long start)>((int)length, (seed, start), (span, state) =>
		{
			for (var i = 0; i < span.Length; i++)
			{
				span[i] = state.seed[SeedIndex(seed.Length, i + state.start)];
			}
		});
	}

	private static (string, long, long) Parse(string input)
	{
		var lines = input.Lines();
		return (lines[0][6..], long.Parse(lines[1][16..]) - 1L, long.Parse(lines[2][17..]));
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
	private static long ChunkIndex(int seedLength, long i) =>
		i < seedLength ? 0L : (long)((double.Sqrt(1.0d + 8.0d * (i - seedLength)) + 1.0d) / 2.0d);

	private static long IndexInChunk(int seedLength, long i)
	{
		if (i < seedLength)
		{
			return i;
		}

		var chunk = ChunkIndex(seedLength, i);
		var nextChunkStart = (chunk * (chunk + 1)) / 2 + seedLength;
		var chunkStart = ((chunk - 1) * (chunk)) / 2 + seedLength;
		var chunkLength = nextChunkStart - chunkStart;
		return chunkLength - (i - chunkStart) - 1;
	}

	private static long SourceIndex(int seedLength, long i) =>
		i < seedLength ? i : ChunkIndex(seedLength, i) - 1 + IndexInChunk(seedLength, i);

	private static int SeedIndex(int seedLength, long i) =>
		i < seedLength ? (int)i : SeedIndex(seedLength, SourceIndex(seedLength, i));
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
