import std/[strutils, sequtils, tables, algorithm, sugar]

proc solve_day1 =
  let f = open("input.txt", FileMode.fmRead)
  var map = initTable[int, int]()
  for l in lines(f):
    let v = parseInt(l)
    map[v] = map.getOrDefault(v, 0) + 1
  #
  var count_arr = map.pairs.toSeq
  # sort
  count_arr.sort((x,y) => cmp(y[1], x[1]))
  #part1
  var part1 = count_arr[0..2].mapIt(it[0]).foldl(a * b)
  echo "part1 ", part1

  # part2
  var part2 = count_arr[len(count_arr)-3..len(count_arr)-1].mapIt(it[0]).foldl(a*b)
  echo "part2 ", part2
#

solve_day1()
