import scala.util.chaining.*
import scala.compiletime.ops.double
import scala.collection.immutable.TreeSet
import scala.util.boundary.*
import scala.util.boundary

case class LRange(st: Long, ed: Long)

def get_input(istest: Boolean = true): Array[LRange] = {
  @inline def conv(s: String): LRange = {
    val a = s.split("-")
    LRange(a(0).toLong, a(1).toLong)
  }

  if istest then 
    Array(LRange(5, 8), LRange(0,2), LRange(4,7))
  else
    val lines = scala.io.Source.fromFile("./src/main/resources/input.txt")    
    val res = 
      for 
        line <- lines.getLines()
        if line != ""
      yield conv(line)     
    val res2 = res.toArray
    lines.close()
    res2
}

def check(r: LRange, sset: TreeSet[LRange]): TreeSet[LRange] = {
  var ischecked = false
  var oldset = Option.empty[LRange]
  var newset = Option.empty[LRange]
  boundary {
    for s <- sset do
      if s.st <= r.st && r.st <= s.ed then
        ischecked = true
        if r.ed > s.ed then
          newset = Some(LRange(s.st, r.ed))
          oldset = Some(s)
        boundary.break()
      else if r.ed <= s.ed then
        ischecked = true
        oldset = Some(s)
        newset = Some(LRange(scala.math.min(r.st, s.st), scala.math.max(r.ed, s.ed)))
        boundary.break()      
  }
  var nset = sset
  if ischecked then
    if oldset.nonEmpty then
      nset = sset - oldset.get
    if newset.nonEmpty then
      nset = nset + newset.get
    nset
  else
    sset + r
}

def get_result(i: Long, sset: TreeSet[LRange]): Long = {
  if sset.isEmpty then i
  else
      val h = sset.head
      if i < h.st then i
      else get_result(h.ed+1, sset.tail)
}

def get_result2(i: Long, sset: TreeSet[LRange], acc: Long): Long = {
  if i > 4294967295L then acc
  else if sset.isEmpty then acc
  else
    val h = sset.head
    if i < h.st then 
      val v = h.st - i
      get_result2(h.ed+1, sset.tail, acc+v)
    else
      get_result2(h.ed+1, sset.tail, acc)
}

@main def solve_part1(): Unit = {
  val input = get_input(false).sortBy(r => r.st)
  given order: Ordering[LRange] = Ordering.by(v => v.st)
  var rset = TreeSet.empty[LRange] 
  for i <- input do
    rset = check(i, rset) 
    //println(rset)
  val result = get_result(0, rset)
  println(result)
  val result2 = get_result2(0, rset, 0)
  println(result2)
}