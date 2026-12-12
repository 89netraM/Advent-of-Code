using System.Collections.Generic;
using System.Linq;
using AoC.Year2026.Day9Backend.Database;
using AoC.Year2026.Day9Backend.Models;
using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Mvc;
using Microsoft.EntityFrameworkCore;
using Microsoft.Extensions.Configuration;
using Microsoft.Extensions.DependencyInjection;

var builder = WebApplication.CreateBuilder(args);

builder.Services.AddDbContext<PuzzleContext>(
	(sp, options) => options.UseSqlite(sp.GetRequiredService<IConfiguration>().GetConnectionString("database"))
);
builder.Services.AddHostedService<StartupMigration>();
builder.Services.AddHostedService<StartupSeed>();

await using var app = builder.Build();

app.MapGet("api/problems", async ([FromServices] PuzzleContext puzzleContext, [FromQuery] int? after) =>
{
	var query = puzzleContext.Problems.AsNoTracking().OrderBy(p => p.Size).ThenBy(p => p.Id).AsAsyncEnumerable();
	if (after is not null)
	{
		var fromProblem = await puzzleContext.Problems.FindAsync(after.Value);
		if (fromProblem is null)
		{
			return Results.BadRequest();
		}
		query = query.SkipWhile(p => p.Id != fromProblem.Id).Skip(1);
	}
	return await query.FirstOrDefaultAsync() is { } problem ? Results.Ok(problem) : Results.NotFound();
});

app.MapPost(
	"api/solutions",
	async (
		[FromServices] PuzzleContext puzzleContext,
		[FromQuery] int problem,
		[FromQuery] string user,
		[FromBody] List<HashSet<Point>> paths
	) =>
	{
		var solvedProblem = await puzzleContext.Problems.FindAsync(problem);
		if (solvedProblem is null)
		{
			return Results.BadRequest();
		}
		var previousSolution = await puzzleContext.Solutions.FirstOrDefaultAsync(s => s.Id == problem && s.User == user);
		if (previousSolution is not null)
		{
			previousSolution.Paths = paths;
		}
		else
		{
			puzzleContext.Solutions.Add(
				new()
				{
					Problem = solvedProblem,
					User = user,
					Paths = paths,
				}
			);
		}
		await puzzleContext.SaveChangesAsync();
		return Results.Accepted();
	}
);

app.MapGet("api/solutions", async ([FromServices] PuzzleContext puzzleContext) =>
	puzzleContext.Solutions.AsNoTracking().AsAsyncEnumerable()
);

await app.RunAsync();
