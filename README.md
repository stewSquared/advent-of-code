# Advent of Code Solutions

My Solutions to [Advent of Code](https://adventofcode.com), written in Scala 3

## Links
- 📊 I have a [leaderboard](https://adventofcode.com/leaderboard/private/view/1567548?view_key=0c5c90d4)! Code to join is `1567548-37bb9c26`
- 🔴 I live stream these solutions on [Twitch](https://twitch.tv/stewSquared) and [YouTube](https://youtube.com/@stewSquared).
- 💬 Comments and questions? Come chat in [Discord](https://sqrd.cc/discord).

## Advent of Code 2026

[Solutions and Breakdown](src/main/scala/2026/)

[Live Recordings Playlist](https://studio.youtube.com/playlist/PLQWtNTlQRd4U/videos)

Individual solutions:
|   |   |   |   |
|---|---|---|---|
|[01](src/main/scala/2026/Day01.worksheet.sc)|[02](src/main/scala/2026/Day02.worksheet.sc)|[03](src/main/scala/2026/Day03.worksheet.sc)|[04](src/main/scala/2026/Day04.worksheet.sc)|
|[05](src/main/scala/2026/Day05.worksheet.sc)|[06](src/main/scala/2026/Day06.worksheet.sc)|[07](src/main/scala/2026/Day07.worksheet.sc)|[08](src/main/scala/2026/Day08.worksheet.sc)|
|[09](src/main/scala/2026/Day09.worksheet.sc)|[10](src/main/scala/2026/Day10.worksheet.sc)|[11](src/main/scala/2026/Day11.worksheet.sc)|[12](src/main/scala/2026/Day12.worksheet.sc)|

## Usage

Solutions are in Scala 3 worksheet files. To run these, files need to be opened in an editor running [Metals](https://scalameta.org/metals/). Intellij *might* also work, but I haven't used its worksheets.

Input files are not distributed, as per the AoC creator's request. A [script](input.sh) is included that will save your problem input to the appropriate path. To use it, you will need your advent of code session key:

```bash
AOC_SESSION=<your session key here>
source ./input.sh
aoc-input <year> <day>
```
