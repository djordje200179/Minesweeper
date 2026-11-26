# Minesweeper

An F# Minesweeper game with command-line and graphical interfaces. Every board requires at least one mine and one safe cell.

## Requirements

- .NET 11 SDK

Run the following commands from the repository root.

## Play

Command-line interface:

```shell
dotnet run --project CLI
```

Choose `r` to reveal or `f` to flag/unflag, then enter the row and column as `y x`. Coordinates start at zero.

Graphical interface:

```shell
dotnet run --project GUI
```

Left-click to reveal and right-click to flag/unflag. The first reveal is safe in both interfaces.

## Build and test

```shell
dotnet build Minesweeper.sln
dotnet test Core.Tests
```

## Project structure

- `Core`: game rules and mine layouts
- `CLI` and `GUI`: playable interfaces
- `Core.Tests`: tests for the core

## Fixed layouts

`MineLayout.create` accepts a 2D Boolean array (`true` for a mine) and returns an error if it is empty or non-zero-based. The array must contain at least one mine and one safe cell; these preconditions are asserted only when assertions are enabled, normally in Debug builds. Pass a successfully created layout to `Board.fromLayout` to create a board.

Unlike a randomly generated board, a fixed layout can have a mine at the first revealed cell.

When calling `MineLayout.generate` directly, supply a valid mine count and an in-bounds cell to avoid. These preconditions are asserted only when assertions are enabled, normally in Debug builds.
