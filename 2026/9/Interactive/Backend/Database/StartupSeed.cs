using System.IO;
using System.Reflection;
using System.Threading;
using System.Threading.Tasks;
using AoC.Library;
using Microsoft.EntityFrameworkCore;
using Microsoft.Extensions.DependencyInjection;
using Microsoft.Extensions.Hosting;

namespace AoC.Year2026.Day9Backend.Database;

public class StartupSeed(IServiceScopeFactory scopeFactory) : IHostedService
{
	public async Task StartAsync(CancellationToken cancellationToken)
	{
		using var scope = scopeFactory.CreateScope();
		var dbContext = scope.ServiceProvider.GetRequiredService<PuzzleContext>();
		if (await dbContext.Problems.AnyAsync(cancellationToken))
		{
			return;
		}
		using var reader = new StreamReader(
			Assembly.GetExecutingAssembly().GetManifestResourceStream("AoC.Year2026.Day9Backend.input.txt")!
		);
		var input = reader.ReadToEnd();
		var map = input.ToMap();
		Day9.FillDeducible(map);
		foreach (var hole in Day9.FindHoles(map))
		{
			var ports = Day9.FindPorts(map, hole);
			dbContext.Problems.Add(
				new()
				{
					Size = hole.Count,
					Ports = [.. ports],
					Positions = [.. hole],
					Solutions = [],
				}
			);
		}
		await dbContext.SaveChangesAsync(cancellationToken);
	}

	public Task StopAsync(CancellationToken cancellationToken) => Task.CompletedTask;
}
