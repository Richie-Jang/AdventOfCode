# This is just an example to get you started. A typical binary package
# uses this file as the main entry point of the application.

import std/deques
import std/strutils
import std/math

let test1 = "((("

proc handle_sign(s: string): int =
  var st_left = initDeque[char](10)
  var st_right = initDeque[char](10)
  for c in s:
    if c == '(':
      st_left.addLast('(')
    elif c == ')':
      st_right.addLast(')')
  let left_len = st_left.len
  let right_len = st_right.len
  result = left_len - right_len

proc search_basement(s: string, pos: int, acc: int): int =
  if pos >= s.len:
    return pos
  let v = s[pos]
  let v2 =
    case v
    of '(':
      acc + 1
    else:
      acc - 1
  if v2 == -1:
    return pos + 1
  search_basement(s, pos + 1, v2)

when isMainModule:
  let inpfile = r"./src/input.txt"
  var res: seq[int] = @[]
  for l in lines(inpfile):
    let l2 = l.strip(leading = false)
    res.add(handle_sign(l2))
  echo "part1: ", sum(res)

  # part2
  let content = readFile(inpfile).strip()
  echo "file loaded."
  echo "part2: ", search_basement(content, 0, 0)
