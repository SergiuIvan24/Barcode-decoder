import Types.{Bit, Digit, Even, Odd, NoParity, One, Parity, Pixel, Str, Zero}
import scala.collection.immutable

object Decoder {
  // TODO 1.1
  def toBit(s: Char): Bit = {
    s match
      case '0' => Zero
      case '1' => One
      case _ => throw new IllegalArgumentException(s"Invalid bit character: $s")
  }
  def toBit(s: Int): Bit = {
    s match
      case 0 => Zero
      case 1 => One
      case _ => throw new IllegalArgumentException(s"Invalid bit value: $s")
  }

  // TODO 1.2
  def complement(c: Bit): Bit = {
    c match
      case One => Zero
      case Zero => One
  }

  // TODO 1.3
  val LStrings: List[String] = List("0001101", "0011001", "0010011", "0111101", "0100011",
    "0110001", "0101111", "0111011", "0110111", "0001011")
  val leftOddList: List[List[Bit]] = LStrings.map(_.map(toBit(_)).toList) // codificări L
  val rightList: List[List[Bit]] = leftOddList.map(_.map(complement(_)).toList) // codificări R
  val leftEvenList: List[List[Bit]] = rightList.map(_.reverse)// codificări  G

  // TODO 1.4
  def group[A](l: List[A]): List[List[A]] = {
    def aux[A](curr : List[A], l : List[A]) : List[List[A]]= {
      l match
        case Nil =>
          if(curr.nonEmpty) List(curr.reverse)
          else Nil
        case x :: xs =>
          if(curr.isEmpty) aux(List(x), xs)
          else if(x == curr.head) aux(x :: curr, xs)
          else curr.reverse :: aux(List(x), xs)
    }
    aux(Nil, l)
  }

  // TODO 1.5
  def runLength[A](l: List[A]): List[(Int, A)] = {
    val l1 = group(l).map(_.length)
    val l2 = group(l).map(_.head)
    l1.zip(l2)
  }

  case class RatioInt(n: Int, d: Int) extends Ordered[RatioInt] {
    require(d != 0, "Denominator cannot be zero")
    private val gcd = BigInt(n).gcd(BigInt(d)).toInt
    val a = n / gcd // numărător
    val b = d / gcd // numitor

    override def toString: String = s"$a/$b"

    override def equals(obj: Any): Boolean = obj match {
      case that: RatioInt => this.a.abs == that.a.abs &&
        this.b.abs == that.b.abs &&
        this.a.sign * this.b.sign == that.a.sign * that.b.sign
      case _ => false
    }

    // TODO 2.1
    def -(other: RatioInt): RatioInt = {
      new RatioInt(this.a * other.b - this.b * other.a, this.b * other.b)
    }
    def +(other: RatioInt): RatioInt = {
      new RatioInt(this.a * other.b + this.b * other.a, this.b * other.b)
    }
    def *(other: RatioInt): RatioInt = {
      new RatioInt(this.a * other.a, this.b * other.b)
    }
    def /(other: RatioInt): RatioInt = {
      this * new RatioInt(other.b, other.a)
    }

    // TODO 2.2
    def compare(other: RatioInt): Int = {
      if(this.a * other.b < this.b* other.a) -1
      else if(this.a * other.b > this.b * other.a) 1
      else 0
    }
  }

  // TODO 3.1
  def scaleToOne[A](l: List[(Int, A)]): List[(RatioInt, A)] = {
    val sum = l.foldRight(0)((pair, acc) => acc + pair._1)
    l.map((count, elem) => (new RatioInt(count, sum), elem))
  }

  // TODO 3.2
  def scaledRunLength(l: List[(Int, Bit)]): (Bit, List[RatioInt]) = {
    val bit = l.head._2
    val l1 = scaleToOne(l)
    (bit, l1.map(_._1))
  }

  // TODO 3.3
  def toParities(s: Str): List[Parity] = {
    s.map((c) => if(c == 'G') Even else Odd)
  }

  // TODO 3.4
  val PStrings: List[String] = List("LLLLLL", "LLGLGG", "LLGGLG", "LLGGGL", "LGLLGG",
    "LGGLLG", "LGGGLL", "LGLGLG", "LGLGGL", "LGGLGL")
  val leftParityList: List[List[Parity]] = PStrings.map(_.toList).map(toParities)

  // TODO 3.5
  type SRL = (Bit, List[RatioInt])
  val leftOddSRL:  List[SRL] = leftOddList.map((listaBiti) =>
    val NumarAparitiiSiElement = runLength(listaBiti)
    val l2 = scaledRunLength(NumarAparitiiSiElement)
    l2
  )
  val leftEvenSRL:  List[SRL] = leftEvenList.map((listaBiti) =>
    val NumarAparitiiSiElement = runLength(listaBiti)
    val l2 = scaledRunLength(NumarAparitiiSiElement)
    l2
  )
  val rightSRL:  List[SRL] = rightList.map((listaBiti) =>
    val NumarAparitiiSiElement = runLength(listaBiti)
    val l2 = scaledRunLength(NumarAparitiiSiElement)
    l2
  )

  // TODO 4.1
  def distance(l1: SRL, l2: SRL): RatioInt = {
    if (l1._1 != l2._1) RatioInt(100, 1)
    else
      val zipped_list = l1._2.zip(l2._2)
      zipped_list.map((a, b) => if((a-b).compare(RatioInt(0, 1)) < 0) b-a else a-b).foldRight(RatioInt(0, 1))((acc, elem) => acc + elem)
  }

  // TODO 4.2
  def bestMatch(SRL_Codes: List[SRL], digitCode: SRL): (RatioInt, Digit) = {
    val distances = SRL_Codes.map((srl) => distance(srl, digitCode))
    val digits = SRL_Codes.indices.toList
    val finalList = distances.zip(digits)
    finalList.minBy(_._1)
  }
  // TODO 4.3
  def bestLeft(digitCode: SRL): (Parity, Digit) = {
    val (dist1, digit1) = bestMatch(leftOddSRL, digitCode)
    val (dist2, digit2) = bestMatch(leftEvenSRL, digitCode)
    if (dist1 < dist2) (Odd, digit1)
    else (Even, digit2)
  }

  // TODO 4.4
  def bestRight(digitCode: SRL): (Parity, Digit) = {
    val (dist, digit) = bestMatch(rightSRL, digitCode)
    (NoParity, digit)
  }

  def chunkWith[A](f: List[A] => (List[A], List[A]))(l: List[A]): List[List[A]] = {
    l match {
      case Nil => Nil
      case _ =>
        val (h, t) = f(l)
        h :: chunkWith(f)(t)
    }
  }

  def chunksOf[A](n: Int)(l: List[A]): List[List[A]] =
    chunkWith((l: List[A]) => l.splitAt(n))(l)

  // TODO 4.5
  def findLast12Digits(rle:  List[(Int, Bit)]): List[(Parity, Digit)] = {
    if(rle.length != 59) {
      throw new IllegalArgumentException("Secvența nu are 59 de biți!")
    } else {
      val aux = rle.drop(3).take(24) ++ rle.drop(32).take(24)

      val group1 = chunksOf(4)(aux.take(24))
      val group2 = chunksOf(4)(aux.drop(24))

      val left = group1.map(scaledRunLength)
      val right = group2.map(scaledRunLength)

      val leftParity = left.map(bestLeft)
      val rightParity = right.map(bestRight)

      leftParity ++ rightParity
    }
  }

  // TODO 4.6
  def firstDigit(l: List[(Parity, Digit)]): Option[Digit] = {
    val left = l.take(6).map(_._1)
    leftParityList.zipWithIndex.collectFirst {
      case (elem, index) if elem == left => index
    }
  }

  // TODO 4.7
  def checkDigit(l: List[Digit]): Digit = {
    val listWithIndex = l.zipWithIndex
    val listWithWeight = listWithIndex.map((elem, index) =>
      if(index % 2 == 0) (elem, 1)
      else (elem, 3)
    )
    val sum = listWithWeight.foldRight(0)((pair, sum) => sum + pair._1*pair._2)
    (10 - sum % 10) % 10
  }

  // TODO 4.8
  def verifyCode(code: List[(Parity, Digit)]): Option[String] = {
    if (code.length != 13) {
      None
    } else {
      if(firstDigit(code.drop(1)).get != code.head._2) {
        None
      } else {
        val lastDigit = checkDigit(code.take(12).map(_._2))
        if(lastDigit != code.last._2) {
          None
        } else {
          Option(code.map(_._2).foldLeft("")((acc, digit) => acc + digit.toString))
        }
      }
    }
  }

  // TODO 4.9
  def solve(rle:  List[(Int, Bit)]): Option[String] = {
    if(rle != Nil) {
      val last12Digits = findLast12Digits(rle)
      val first = firstDigit(last12Digits)
      first match
        case None => None
        case Some(x) => verifyCode((NoParity, x) :: last12Digits)
    } else {
      None
    }
  }

  def checkRow(row: List[Pixel]): List[List[(Int, Bit)]] = {
    val rle = runLength(row);

    def condition(sl: List[(Int, Pixel)]): Boolean = {
      if (sl.isEmpty) false
      else if (sl.size < 59) false
      else sl.head._2 == 1 &&
        sl.head._1 == sl.drop(2).head._1 &&
        sl.drop(56).head._1 == sl.drop(58).head._1
    }

    rle.sliding(59, 1)
      .filter(condition)
      .toList
      .map(_.map(pair => (pair._1, toBit(pair._2))))
  }
}

