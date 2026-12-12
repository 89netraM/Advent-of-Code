using System.Collections.Generic;
using System.Text.Json;
using AoC.Year2026.Day9Backend.Models;
using Microsoft.EntityFrameworkCore;
using Microsoft.EntityFrameworkCore.Storage.ValueConversion;

namespace AoC.Year2026.Day9Backend.Database;

public class PuzzleContext(DbContextOptions<PuzzleContext> options) : DbContext(options)
{
	public required DbSet<Problem> Problems { get; init; }
	public required DbSet<Solution> Solutions { get; init; }

	protected override void OnModelCreating(ModelBuilder modelBuilder)
	{
		var problemBuilder = modelBuilder.Entity<Problem>();
		problemBuilder.HasMany(p => p.Solutions).WithOne(s => s.Problem);
		problemBuilder
			.Property(p => p.Positions)
			.HasConversion(
				new ValueConverter<HashSet<Point>, string>(
					v => JsonSerializer.Serialize(v, (JsonSerializerOptions?)null),
					s => JsonSerializer.Deserialize<HashSet<Point>>(s, (JsonSerializerOptions?)null)!
				)
			);
		problemBuilder
			.Property(p => p.Ports)
			.HasConversion(
				new ValueConverter<HashSet<Port>, string>(
					v => JsonSerializer.Serialize(v, (JsonSerializerOptions?)null),
					s => JsonSerializer.Deserialize<HashSet<Port>>(s, (JsonSerializerOptions?)null)!
				)
			);

		var solutionBuilder = modelBuilder.Entity<Solution>();
		solutionBuilder.HasOne(s => s.Problem).WithMany(p => p.Solutions);
		solutionBuilder.HasIndex(s => new { s.Id, s.User });
		solutionBuilder
			.Property(s => s.Paths)
			.HasConversion(
				new ValueConverter<List<HashSet<Point>>, string>(
					v => JsonSerializer.Serialize(v, (JsonSerializerOptions?)null),
					s => JsonSerializer.Deserialize<List<HashSet<Point>>>(s, (JsonSerializerOptions?)null)!
				)
			);
	}
}
