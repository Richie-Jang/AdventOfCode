import std/[sequtils, strutils, heapqueue, sets]

type State = ref object
  dist: int
  x: int
  y: int

proc `<`(a,b: State): bool =
  a.dist < b.dist

var grid: seq[seq[char]]
var number: int

proc load_input_file(istest: bool = true) =
  let filename = if istest:
    number = 10
    "./src/test.txt"
  else:
    number = 1352
    "./src/input.txt"
    
  grid = newSeq[seq[char]](300)
  for i in 0 .. high(grid):
    grid[i] = newSeq[char](300)

proc update_grid() =
  proc get_value(x,y: int): int =
    x * x + 3 * x + 2 * x * y + y + y * y
  proc check_coord(x,y: int) =
    let v1 = get_value(x,y) + number
    let v2 = toBin(v1, 32)
    let v3 = v2.toSeq.countIt(it == '1')
    if v3 mod 2 == 0:
      grid[y][x] = '.'
    else:
      grid[y][x] = '#'

  for y in 0..grid.len - 1:
    for x in 0..grid[0].len - 1:
      check_coord(x,y)

proc print_grid() =
  for y in 0..grid.len - 1:
    echo grid[y].join("")

proc search_path(sx,sy: int, gx,gy: int): int =
    let dirs = [(-1, 0), (1, 0), (0, -1), (0, 1)]
    var visited = initHashSet[(int,int)]()
    var pq = initHeapQueue[State]()
    pq.push(State(dist: 0, x: sx, y: sy))
    while pq.len > 0:
      let s = pq.pop()
      if s.x == gx and s.y == gy:
        return s.dist
      visited.incl((s.x, s.y))
      for (dx,dy) in dirs:
        let nx = s.x + dx
        let ny = s.y + dy
        if nx < 0 or nx > grid[0].len - 1 or ny < 0 or ny > grid.len - 1: continue
        if grid[ny][nx] == '#': continue
        if (nx,ny) in visited: continue
        pq.push(State(dist: s.dist + 1, x: nx, y: ny))
    return -1

proc search_xy_by_step(sx,sy: int, step: int): int =
  let dirs = [(-1, 0), (1, 0), (0, -1), (0, 1)]
  var visited = initHashSet[(int,int)]()
  var pq = initHeapQueue[State]()
  var collects = initHashSet[(int,int)]()
  pq.push(State(dist: 0, x: sx, y: sy))
  collects.incl((sx,sy))
  while pq.len > 0:
    let s = pq.pop()
    visited.incl((s.x, s.y))
    if s.dist <= step:
      collects.incl((s.x, s.y))
    
    for (dx,dy) in dirs:
      let nx = s.x + dx
      let ny = s.y + dy
      if nx < 0 or nx > grid[0].len - 1 or ny < 0 or ny > grid.len - 1: continue
      if grid[ny][nx] == '#': continue
      if (nx,ny) in visited: continue
      if s.dist + 1 > step: continue
      pq.push(State(dist: s.dist + 1, x: nx, y: ny))

  #echo collects
  return collects.len

proc main() =
  load_input_file(false)
  update_grid()
  echo "part1: ", search_path(1,1,31,39)
  # solve part2
  echo "part2: ", search_xy_by_step(1,1,50)

when isMainModule:
  main()
