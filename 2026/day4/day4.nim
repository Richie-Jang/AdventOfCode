import std/[strutils, sequtils, strformat]


proc get_min_chars(s: string): int =
  for i in 0..<len(s):
    var cs = s[0..i]
    var is_check = true
    for j in countup(i+1, len(s), len(cs)):
      var k = j + len(cs)
      if k > len(s):
        k = len(s)
      var comp = s[j..<k]
      let comp_len = len(comp)
      var cs2 = cs[0..<comp_len]
      #echo &"cs: {cs}, comp: {comp}, cs2: {cs2}"
      # check '?'
      for l in 0..<comp_len:
        if cs2[l] == '?':
          if comp[l] != '?':
            cs2[l] = comp[l]
            cs[l] = cs2[l]
        if comp[l] == '?':
          if cs2[l] != '?':
            comp[l] = cs2[l]
      # compared
      if cs2 != comp:
        is_check = false
        break
      #if
    if is_check: return len(cs)      
    #
  #
  return len(s)
#

proc solve_part1() =
  let lines = readFile("./input.txt").splitLines
  let sum = lines.mapIt(get_min_chars(it)).foldl(a+b)
  echo &"part1: {sum}"
  #
#

proc solve_part2() =
  let lines = readFile("input.txt").splitLines
  let total_line = lines.join("")

  let part2 = get_min_chars(total_line)
  echo &"part2: {part2}"

#

solve_part1()
solve_part2()
