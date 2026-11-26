# Minesweeper

An F# Minesweeper game with command-line and graphical interfaces.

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

`MineLayout.create` accepts a non-empty, zero-based 2D Boolean array (`true` for a mine). Pass the result to `Board.fromLayout` to create a board.

Unlike a randomly generated board, a fixed layout can have a mine at the first revealed cell. An all-mine layout is allowed and is considered cleared because it has no safe cells to reveal.
