import sequtils
import strutils
import strformat

type Disc = object
  count: int
  pos: int
  delta: int = 0
  isstart: bool = false

proc turn(d: var Disc) =
  if not d.isstart:
    d.pos += (1 + d.delta)
    d.isstart = true
  else:
    d.pos += 1
  d.pos = d.pos mod d.count

var slots = [
  Disc(count: 17, pos: 1),
  Disc(count: 7, pos: 0, delta: 1),
  Disc(count: 19, pos: 2, delta: 2),
  Disc(count: 5, pos: 0, delta: 3),
  Disc(count: 3, pos: 0, delta: 4),
  Disc(count: 13, pos: 5, delta: 5),
]

#[
var slots = @[
  Disc(count:5, pos: 4),
  Disc(count:2, pos: 1, delta: 1),
]
]#

proc turn_slots() =
  for i in 0..len(slots)-1:
    slots[i].turn()

proc part1() =
  var count = 0
  while true:
    turn_slots()
    #echo fmt"{count} : ", slots.mapIt(it.pos).join(" ")    
    var isfound = true
    for i in slots:
      if i.pos != 0:
        isfound = false
        break
    if isfound:
      echo count 
      break
    count += 1
  #
part1()
