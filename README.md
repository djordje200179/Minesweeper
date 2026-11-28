# Minesweeper

An F# Minesweeper game with command-line and graphical interfaces.

## Requirements

- .NET 11 SDK

Run the following commands from the repository root.

## Run the game

### Command line

```shell
dotnet run --project CLI
```

### Graphical interface

```shell
dotnet run --project GUI
```

## Controls

- **Levels:** Beginner (9×9, 10 mines), Intermediate (16×16, 40 mines), and Expert (30 columns × 16 rows, 99 mines), defined in `Core/Level.fs`.
- **Command line:** Choose a level by number, then enter `r` to reveal or `f` to flag/unflag and enter the row and column as `y x`. Coordinates start at zero.
- **Graphical interface:** Choose a level from the start menu. Use **New game** to restart that level or **Change level** to return to the menu. Left-click to reveal and right-click to flag/unflag. With the keyboard, use Tab to select a cell, Enter or Space to reveal it, and F to flag/unflag it. Game results use zero-based row and column numbers.

The first reveal is safe on randomly generated boards. Fixed layouts do not have this guarantee.

## Build and test

```shell
dotnet build Minesweeper.sln
dotnet test Core.Tests
```

## Projects

- `Core`: game rules and mine layouts
- `CLI` and `GUI`: playable interfaces
- `Core.Tests`: tests for the core

## Fixed mine layouts

A mine layout is a `Grid<bool>`. Create one from rows with `Grid.ofRows` (`true` for a mine), then pass the grid to `Board.fromLayout`.
