using Microsoft.EntityFrameworkCore.Migrations;

#nullable disable

namespace AoC.Year2026.Day9Backend.Database.Migrations;

/// <inheritdoc />
public partial class _20261212104226_Init : Migration
{
    /// <inheritdoc />
    protected override void Up(MigrationBuilder migrationBuilder)
    {
        migrationBuilder.CreateTable(
            name: "Problems",
            columns: table => new
            {
                Id = table.Column<int>(type: "INTEGER", nullable: false)
                    .Annotation("Sqlite:Autoincrement", true),
                Size = table.Column<int>(type: "INTEGER", nullable: false),
                Positions = table.Column<string>(type: "TEXT", nullable: false),
                Ports = table.Column<string>(type: "TEXT", nullable: false)
            },
            constraints: table =>
            {
                table.PrimaryKey("PK_Problems", x => x.Id);
            });

        migrationBuilder.CreateTable(
            name: "Solutions",
            columns: table => new
            {
                Id = table.Column<int>(type: "INTEGER", nullable: false)
                    .Annotation("Sqlite:Autoincrement", true),
                ProblemId = table.Column<int>(type: "INTEGER", nullable: false),
                User = table.Column<string>(type: "TEXT", nullable: false),
                Paths = table.Column<string>(type: "TEXT", nullable: false)
            },
            constraints: table =>
            {
                table.PrimaryKey("PK_Solutions", x => x.Id);
                table.ForeignKey(
                    name: "FK_Solutions_Problems_ProblemId",
                    column: x => x.ProblemId,
                    principalTable: "Problems",
                    principalColumn: "Id",
                    onDelete: ReferentialAction.Cascade);
            });

        migrationBuilder.CreateIndex(
            name: "IX_Solutions_Id_User",
            table: "Solutions",
            columns: new[] { "Id", "User" });

        migrationBuilder.CreateIndex(
            name: "IX_Solutions_ProblemId",
            table: "Solutions",
            column: "ProblemId");
    }

    /// <inheritdoc />
    protected override void Down(MigrationBuilder migrationBuilder)
    {
        migrationBuilder.DropTable(
            name: "Solutions");

        migrationBuilder.DropTable(
            name: "Problems");
    }
}
