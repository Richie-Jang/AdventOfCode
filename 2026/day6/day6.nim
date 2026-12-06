import std/[strutils, tables, sets, math, deques, streams, sequtils, strformat]

proc solve_part1() = 
  #let inp = newFileStream("test_input.txt")
  let inp = newFileStream("input.txt")
  defer: inp.close()

  var adjs = initTable[int, HashSet[int]]()
  var checks = initHashSet[int]()
  
  proc parse(s: string) =
    let ss = s.split("-")
    let a = ss[0].parseInt
    checks.incl(a)
    let b = ss[1].split(",").mapIt(it.parseInt)
    if a in adjs:
      adjs[a].incl(b.toHashSet)
    else:
      adjs[a] = b.toHashSet 
    for j in b:
      checks.incl(j)
      var arr = adjs.getOrDefault(j, initHashSet[int]())
      arr.incl(a)
      adjs[j] = arr
      
  #
  
  for l in inp.lines:
    parse(l)

  let area = checks.len
  echo "area: ", area
  let length = sqrt(area.toFloat).toInt
  echo "length ", length

  var grid = newSeqWith(length, newSeq[int](length))

  proc get_corners(): seq[int] = 
    adjs.pairs.toSeq.filterIt(it[1].len == 2).mapIt(it[0])

  proc fill_corner_grid(step: int, all_checks: var HashSet[int]) =
    let corns = get_corners()
    let f = 
      if step == 0: corns[0] 
      else:
        let a1 = grid[step-1][step]
        let b1 = grid[step][step-1]
        
        let fff = adjs[a1].intersection(adjs[b1])
        #echo &"searching first value : {a1} {b1} on step:{step} {fff}"
        fff.toSeq[0]
    echo &"starting point : {f}, step: {step}"
    grid[step][step] = f

    var q = initDeque[int]()
    q.addLast(grid[step][step])

    var seens = initHashSet[int]()
    seens.incl(grid[step][step])

    let dirs = @[(0, 1), (1,0), (0,-1), (-1,0)]
    var dir_idx = 0
    var 
      curx = step
      cury = step
    
    proc update_pos() =
      let (a,b) = dirs[dir_idx]
      cury += a
      curx += b

    while q.len > 0:
      let cur = q.popFirst
      let nxs = adjs[cur]
      #echo &"cur => {cur} => {nxs}, queue: {q}"
      for n in nxs:
        if n in seens: continue
        let nnn = adjs[n].len
        if nnn == 3:
          update_pos() 
          grid[cury][curx] = n
          #echo "3=> ",cury, " ", curx, "=> ",n
          seens.incl(n)
          q.addLast(n)
          break
        if nnn == 2:
          update_pos()
          grid[cury][curx] = n
          #echo "2=> ",cury, " ", curx, "=> ",n
          seens.incl(n)
          dir_idx += 1
          q.addLast(n)
          break
    #

    echo &"seens count: {seens.len}"

    #update seens
    for i in adjs.keys:
      adjs[i] = adjs[i].difference(seens)
    # update
    all_checks = all_checks.union(seens)
  #

  let rep_count = length div 2
  var all_checks = initHashSet[int]()
  for i in 0 ..< rep_count:
    echo &"687 => {adjs[687]}"
    fill_corner_grid(i, all_checks)
  
  let part1 = checks.difference(all_checks).toSeq[0]
  echo &"part1: {part1}"

  # part2
  grid[length div 2][length div 2] = part1

  block searching:
    for y in 0..<length:
      for x in 0..<length:
        if grid[y][x] == 2026:
          echo &"y: {y}, x: {x}"
          break searching

solve_part1()
