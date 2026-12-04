import strutils
import sequtils
import sets

type coord = tuple[x: int, y: int]

proc solve_part1() =
  let f = r"./src/input.txt"
  let s = readFile(f).strip(leading = false)
  var res = initHashSet[coord](100)
  res.incl((0, 0))
  var (cx, cy) = (0, 0)
  for c in s:
    case c
    of '>':
      cx += 1
    of '<':
      cx -= 1
    of '^':
      cy += 1
    else:
      cy -= 1
    res.incl((cx, cy))
  echo "part1: ", res.len

proc handle_line(s: string): int =
  var res1 = initHashSet[coord](100)
  var res2 = initHashSet[coord](100)
  var cur1 = (0, 0)
  var cur2 = (0, 0)
  var count = 0
  for c in s:
    let m = count mod 2
    case c
    of '>':
      if m == 0:
        cur1[0] += 1
      else:
        cur2[0] += 1
    of '<':
      if m == 0:
        cur1[0] -= 1
      else:
        cur2[0] -= 1
    of '^':
      if m == 0:
        cur1[1] += 1
      else:
        cur2[1] += 1
    else:
      if m == 0:
        cur1[1] -= 1
      else:
        cur2[1] -= 1
    let fc = if m == 0: cur1 else: cur2
    if m == 0:
      res1.incl(fc)
    else:
      res2.incl(fc)
    inc(count)

  var hap = union(res1, res2)
  hap.incl((0, 0))
  result = hap.len

proc solve_part2() =
  let f = r"./src/input.txt"
  let s = readFile(f).strip(leading = false)
  echo "part2: ", handle_line(s)

when isMainModule:
  solve_part1()
  solve_part2()
