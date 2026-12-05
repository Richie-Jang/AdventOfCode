import std/[strutils, sequtils, algorithm, sets, options]
import regex

type
  ActKind = enum
    akNum, akMath, akRep, akOct, akBack

  Action = object
    case kind: ActKind
    of akNum:
      val: int
    of akMath:
      adder: int
      ismul: bool
    of akRep:
      val1: int
      val2: int
    of akOct:
      discard
    of akBack:
      discard

method operate(act: Action, preval: int): int {.base.} =
  case act.kind
  of akNum:
    if preval == 0: return act.val
    return preval * 10 + act.val
  of akMath:
    if act.ismul:
      return preval * act.adder
    return preval div act.adder
  of akOct:
    return toOct(preval, 11).parseInt
  of akBack:
    if preval < 10:
      return 0
    return preval div 10
  of akRep:
    let ss = $preval
    return ss.replace($act.val1, $act.val2).parseInt
#

proc parse_data(s: string): Option[Action] =
  let r = re2"\[(.+)\]"
  var m: RegexMatch2

  if find(s, r, m):
    let data = s[m.group(0)]
    if data[0] == '*':
      return some(Action(kind: akMath, ismul: true, adder: parseInt(data[1..^1])))
    elif data[0] == '/':
      return some(Action(kind: akMath, ismul: false, adder: parseInt(data[1..^1])))
    elif data.contains("->"):
      let a1 = parseInt($data[0])
      let a2 = parseInt($data[^1])
      return some(Action(kind: akRep, val1: a1, val2: a2))
    elif data == "oct":
      return some(Action(kind: akOct))
    elif data == "bksp":
      return some(Action(kind: akBack))
    else:
      return some(Action(kind: akNum, val: parseInt($data)))
  return none(Action)
#

proc solve_part1() =
  let inps = r"[1] [6] [*7] [*6] [/3] [0->7] [1->9] [oct] [bksp]".splitWhitespace.mapIt(parse_data(it)).filterIt(it.isSome)
    .mapIt(it.get)

  var res = newSeq[int]()

  for i in 0..<len(inps):
    for j in 0..<len(inps):
      for k in 0..<len(inps):
        res.add(operate(inps[k], operate(inps[j], operate(inps[i], 0))))
  #

  res = res.filterIt(it != 0).deduplicate().sorted()
  echo res.foldl(a+b)

#solve_part1()

proc solve_part2() =

  let inps = r"[1] [6] [*7] [*6] [/3] [0->7] [1->9] [oct] [bksp]".splitWhitespace.mapIt(parse_data(it)).filterIt(it.isSome)
    .mapIt(it.get)

  var res_set = initHashSet[int]()
  res_set.incl(0)
  var stack = @[0]

  while stack.len > 0:
    let starter = stack.pop()
    for i in inps:
      let v = operate(i, starter)
      if v > 9999: continue
      if v notin res_set:
        res_set.incl(v)
        stack.add(v)

  let res = res_set.toSeq.foldl(a+b)
  echo res
#

solve_part2()