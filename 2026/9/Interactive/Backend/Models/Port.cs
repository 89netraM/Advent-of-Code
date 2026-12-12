using System;
using AoC.Library;

namespace AoC.Year2026.Day9Backend.Models;

public readonly record struct Port(Point PortPosition, Point Position)
{
	public static implicit operator Port(ValueTuple<Vector2, Vector2> pair) => new(pair.Item1, pair.Item2);

	public static implicit operator (Vector2, Vector2)(Port p) => (p.PortPosition, p.Position);
}
