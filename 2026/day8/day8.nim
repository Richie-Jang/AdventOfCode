import std/[strutils, algorithm, tables, strformat]

proc solve_day8_part1() = 

  const 
    seed = "krdhjtcf"
    pw_start = 1589
    pw_length = 16

  #[
  const 
    seed = "abcde"
    pw_start = 60
    pw_length = 8
  ]#

  var line = seed
  let total_length = pw_start + pw_length
  var idx = 0
  while true:
    let cur_len = line.len
    if cur_len > total_length: break 
    let add_count = idx + 1
    let adder = line[idx..<idx + add_count].reversed.join
    line = line & adder
    inc idx
  #

  echo line[pw_start-1..<(pw_start-1) + pw_length]
#

proc solve_day8_part2() = 

  const 
    seed = "krdhjtcf"
    pw_start: int64 = 100000000001589
    pw_length = 16

  let length: int64 = seed.len
  let target_end = pw_start + pw_length - 1

  var lengths = @[length]
  var cur_count = length
  var n = 0
  while cur_count < target_end:
    inc n
    cur_count += n
    lengths.add(cur_count)

  var res = newSeq[char](pw_length)
  for i in 0..<pw_length:    
    var pos = pw_start + int64(i)
    echo pos
    for n in countdown(int64(len(lengths)-1), 1, 1):
      let prev_len = lengths[n-1]
      if pos > prev_len:
        let k = pos - prev_len
        pos = 2 * n - k
    #
    res[i] = seed[pos-1]
  #for
  echo res.join
#


when isMainModule:
  solve_day8_part2()