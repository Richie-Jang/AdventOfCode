# This is just an example to get you started. A typical binary package
# uses this file as the main entry point of the application.
import strutils
import sequtils
import algorithm

let test1 = "2x3x4"

proc compute(s: string): int64 =
  let d = split(s, 'x')
  let d2 = d.map do(x: string) -> int64:
    parseInt(x)
  let v1 = d2[0] * d2[1]
  let v2 = d2[1] * d2[2]
  let v3 = d2[2] * d2[0]
  let sum = 2 * v1 + 2 * v2 + 2 * v3
  let minv = min([v1, v2, v3])
  result = sum + minv

proc compute2(s: string): int64 =
  let d = split(s, 'x')
  var d2 = d.map(
    proc(x: string): int64 =
      parseInt(x)
  )
  sort(d2)
  result = d2[0] + d2[0] + d2[1] + d2[1]
  result += d2[0] * d2[1] * d2[2]

proc solve_part1() =
  let f = r"./src/input.txt"
  var sum: int64 = 0
  for i in lines(f):
    sum += compute(i)
  echo "part1: ", sum

proc solve_part2() =
  let f = r"./src/input.txt"
  var sum: int64
  for i in lines(f):
    sum += compute2(i)
  echo "part2 : ", sum

when isMainModule:
  solve_part1()
  solve_part2()
