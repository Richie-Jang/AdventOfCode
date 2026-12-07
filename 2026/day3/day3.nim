import std/[strutils, sets, strformat]

proc make_grid(f: string): seq[seq[int]] =
  let content = readFile(f)
  let lines = content.splitLines()
  let ysize = len(lines)
  result = newSeq[seq[int]](ysize)
  for i in 0..<ysize:
    let v = lines[i]
    result[i] = newSeq[int](len(v))
    for j in 0..<len(v):
      result[i][j] = if v[j] == '#': 1 else: 0
#
  #proc

proc count_rect(sy, sx: int, grid: seq[seq[int]]): int =
  let width = grid[0].len
  let height = grid.len
  # search x direction
  for x in sx+1..<width:
    if grid[sy][x] == 0: continue
    else:
      #searchy
      let diffx = x - sx
      let ly = sy + diffx
      if ly >= height: continue
      if grid[ly][sx] == 0: continue
      if grid[ly][x] == 0: continue
      #echo fmt"found {sy} {sx} -> {ly} {x}" 
      result += 1
    #
  #for
#proc

proc solve_part1(f: string) =
  var grid = make_grid(f)
  var count = 0
  for y in 0..<grid.len:
    for x in 0..<grid[0].len:
      if grid[y][x] == 1:
        count += count_rect(y,x, grid)
  #
  echo count
#

proc search_rect_with_angle(sy: int, sx: int, grid: seq[seq[int]], sets: var HashSet[HashSet[(int,int)]]): int = 
  # ck1 : x,y
  # ck2 : -y, x
  # ck3 : -y+x, x+y
  let w = grid[0].len
  let h = grid.len
  
  proc bound_check(x,y: int): bool =
    if x < 0 or x >= w: return false
    if y < 0 or y >= h: return false
    true
  #

  for y in sy..<h:
    for x in sx..<w:
      if sy == y and sx == x: continue
      if grid[y][x] == 1:
        # first check
        let dx1 = x-sx
        let dy1 = y-sy
        let (ck2x, ck2y) = (sx + -dy1, sy+dx1)        
        if not bound_check(ck2x, ck2y): continue
        let (ck3x, ck3y) = (sx + (-dy1 + dx1), sy + (dx1+dy1))
        if not bound_check(ck3x, ck3y): continue
        # second check
        if grid[ck2y][ck2x] != 1: continue
        if grid[ck3y][ck3x] != 1: continue
        #echo fmt"{sy},{sx} => {y},{x} => {ck2y},{ck2x} => {ck3y},{ck3x}"
        let cols = @[(sy,sx), (y,x), (ck2y,ck2x), (ck3y,ck3x)].toHashSet
        if cols in sets: 
          continue
        sets.incl(cols)
        inc(result)
      #if
    #for
  #for
#proc

proc solve_part2(f: string) =
  var grid = make_grid(f)
  var count = 0
  var sets = initHashSet[HashSet[(int,int)]]()
  for y in 0..<grid.len:
    for x in 0..<grid[0].len:
      if grid[y][x] == 1:
        count += search_rect_with_angle(y, x, grid, sets)
      #if
    #for
  #for
  echo count
#proc

solve_part2("input.txt")
