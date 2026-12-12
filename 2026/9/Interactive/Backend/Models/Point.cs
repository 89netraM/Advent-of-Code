using AoC.Library;

namespace AoC.Year2026.Day9Backend.Models;

public readonly record struct Point(long X, long Y)
{
	public static implicit operator Point(Vector2 v) => new(v.X, v.Y);

	public static implicit operator Vector2(Point p) => new(p.X, p.Y);
}
