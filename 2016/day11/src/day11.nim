# This is just an example to get you started. A typical binary package
# uses this file as the main entry point of the application.

import std/[sequtils, strutils, algorithm, deques, sets]

type
  Floor = seq[string]

  State = object
    floors: array[1 .. 4, Floor]

let device_count = 4

# init
var state =
  State(floors: [sorted(@["HM", "LM"]), sorted(@["HG"]), sorted(@["LG"]), @[]])

proc print_floors(fl: array[1 .. 4, Floor]): string =
  let fs = map(fl) do(x: seq[string]) -> string:
    "[" & join(x, " ") & "]"
  join(fs, "//")

proc display(s: State, e: int, count: int) =
  echo "--------[ ", count, " ]------------"
  echo "elevator: ", e
  echo print_floors(s.floors)

proc isvalid_floor(f: Floor): bool =
  if f.len == 0:
    return true
  # get G, M

  let (gens, chips) = block:
    var gs, cs: seq[char]
    gs = @[]
    cs = @[]
    for i in f:
      case i[1]
      of 'G':
        gs.add(i[0])
      of 'M':
        cs.add(i[0])
      else:
        discard
    (gs, cs)

  if chips.len == 0 or gens.len == 0:
    return true

  for c in chips:
    let ff = findIt(gens, it == c)
    if ff == -1:
      return false

  true

# need to sort
proc create_state(fl: array[1 .. 4, Floor]): State =
  var res: array[1 .. 4, Floor]
  for i in 1 .. 4:
    var f = fl[i]
    res[i] = sorted(f)
  State(floors: res)

proc is_generator(s: string): bool =
  s[1] == 'G'

proc get_nexts(s: State, ev: int): seq[(State, int)] =
  let elevs = filterIt(@[ev + 1, ev - 1], it >= 1 and it <= 4)
  let curfloor = s.floors[ev]

  for e in elevs:
    var gs: seq[string] = @[]
    var cs: seq[string] = @[]

    # single up and down
    for v in curfloor:
      var nfloors = s.floors
      if is_generator(v):
        gs.add(v)
      else:
        cs.add(v)
      nfloors[e].add(v)
      nfloors[ev] = nfloors[ev].filterIt(it != v)
      if isvalid_floor(nfloors[e]):
        result.add((create_state(nfloors), e))

    # two moves
    if gs.len > 0 and gs.len == 2:
      var nfloors = s.floors
      for g in gs:
        nfloors[e].add(g)
        let fff = nfloors[ev].findIt(it == g)
        nfloors[ev].del(fff)
      if isvalid_floor(nfloors[e]):
        result.add((create_state(nfloors), e))

    if cs.len > 0 and cs.len == 2:
      var nfloors = s.floors
      for g in gs:
        nfloors[e].add(g)
        let fff = nfloors[ev].findIt(it == g)
        nfloors[ev].del(fff)
      if isvalid_floor(nfloors[e]):
        result.add((create_state(nfloors), e))

    if gs.len > 0:
      for g in gs:
        let k = g[0]
        let fff = findIt(cs, it[0] == k)
        if fff == -1:
          continue
        var nfloors = s.floors
        nfloors[e].add(g)
        nfloors[e].add(cs[fff])
        nfloors[ev].del(findIt(nfloors[ev], it == g))
        nfloors[ev].del(findIt(nfloors[ev], it == cs[fff]))
        if isvalid_floor(nfloors[e]):
          result.add((create_state(nfloors), e))

#

proc check_f4(s: State): bool =
  s.floors[4].len == device_count

var queue = initDeque[(int, State, int)](10)
queue.addLast((1, state, 0))

var visits = initHashSet[State]()

while queue.len > 0:
  let p = queue.popFirst()
  visits.incl(p[1])
  display(p[1], p[0], p[2])
  if check_f4(p[1]):
    echo "FOUND: ", p[2]
    break

  for n in get_nexts(p[1], p[0]):
    if visits.contains(n[0]):
      continue

    queue.addLast((n[1], n[0], p[2] + 1))

echo "program done"
