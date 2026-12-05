open Core
open Async

let run () =
  let%map lines = Reader.lines (Lazy.force Reader.stdin) |> Pipe.to_list in
  printf "Part 1: %s\n" (Advent.Day5.part1 lines);
  printf "Part 2: %s\n" (Advent.Day5.part2 lines)

let () =
  Command_unix.run
    (Command.async ~summary:"AoC" (Command.Param.return run))
