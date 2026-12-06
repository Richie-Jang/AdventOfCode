import std/[strutils, sequtils, streams]

proc loading_input(istest: bool): seq[seq[int]] =
  let stm = newFileStream(if istest: "test_input.txt" else: "day2.txt")
  defer: stm.close()
  result = newSeq[seq[int]]()
  for l in stm.lines:
    let s = l.splitWhitespace.mapIt(it.parseInt)
    result.add(s)
#


func check_level(a,b: int): bool =
  if a >= b: true else: false

func check_range(a,b: int): bool =
  let v = abs(a-b)
  if v == 0: return false    
  if v > 3: return false
  true

proc safe_check(inp: seq[int]): bool = 
  #echo "check : ", inp
  result = true
  var cur_level = false
  for i in 0..<inp.len-1:
    let a1 = inp[i]
    let a2 = inp[i+1]
    let ck1 = check_level(a1, a2)
    if i == 0:
      cur_level = ck1
      if not check_range(a1,a2): return false   
      continue

    #echo "  ",a1," => ", a2, " start_up: ", cur_level, " check:", ck1
    if not (cur_level xor ck1):
      if not check_range(a1,a2):
        #echo " ---> check range failed"
        return false
    else:
      return false
#

proc solve_part1(istest: bool) =
  let data = loading_input(istest) 
  let safes = data.filterIt(safe_check(it)) 
  echo safes.len
#

solve_part1(false)

proc safe_check2(inp: seq[int]): bool = 
  if safe_check(inp): return true
  # false case
  let ll = len(inp)
  for i in 0..<ll:
    let ninp = 
      if i == 0: inp[1..<ll]
      else:
        inp[0..<i] & inp[i+1..<ll]
    if safe_check(ninp): return true
  false
#


proc solve_part2(istest: bool) =
  let data = loading_input(istest)
  let safes = data.filterIt(safe_check2(it))
  echo safes.len
#

solve_part2(false)