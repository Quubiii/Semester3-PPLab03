import scala.annotation.tailrec

val list = List(2, 5, 6, 4, 8, -1)
val sortedList = List(1, 2, 3, 4, 5)
val descendingList = List(5, 4, 3, 2, 1)

@tailrec
def sumList(list: List[Int], acc: Int = 0): Int = list match
  case Nil => acc
  case head :: tail => sumList(tail, acc + head)

sumList(list)

def reverseRegular(list: List[Int]): List[Int] = list match
  case Nil => Nil
  case head :: tail => reverseRegular(tail) :+ head

reverseRegular(list)

@tailrec
def reverseTail(list: List[Int], acc: List[Int] = Nil): List[Int] = list match
  case Nil => acc
  case head :: tail => reverseTail(tail, head :: acc)

reverseTail(list)

def isSorted(list: List[Int]): Boolean = list match
  case Nil | _ :: Nil => true
  case a :: b :: tail =>
    a <= b && isSorted(b :: tail)

isSorted(list)
isSorted(sortedList)

def mergeAlternating(list1: List[Any], list2: List[Any]): List[Any] = (list1, list2) match
  case (Nil, _) => list2
  case (_, Nil) => list1
  case (firstHead :: firstTail, secondHead :: secondTail) => firstHead :: secondHead :: mergeAlternating(firstTail, secondTail)

mergeAlternating(list, sortedList)

def mergeByTwo(list1: List[Any], list2: List[Any]): List[Any] = (list1, list2) match
  case (Nil, _) => list2
  case (_, Nil) => list1
  //basic case
  case (a :: b :: tail1, c :: d :: tail2) =>
    a :: b :: c :: d :: mergeByTwo(tail1, tail2)
  //case list1: 2+, list2: exactly 1
  case (a :: b :: tail1, c :: Nil) =>
    a :: b :: c :: mergeByTwo(tail1, Nil)
  //case list1: exactly 1, list2: 2+
  case (a :: Nil, c :: d :: tail2) =>
    a :: c :: d :: mergeByTwo(Nil, tail2)
  case (a :: Nil, c :: Nil) =>
    a :: c ::Nil

mergeByTwo(list, sortedList)

def isSortedDescending(list: List[Int]): Boolean = list match
  case Nil | _ :: Nil => true
  case a :: b :: tail =>
    b <= a && isSortedDescending(b :: tail)

isSortedDescending(list)
isSortedDescending(descendingList)

//JUST FOR TESTING
def factorial(num: Int): Int = num match
  case num if num < 0 => -1
  case 0 | 1 => 1
  case num if num > 1 =>
    val tempnum = num - 1
    num * factorial(tempnum)

factorial(5)
factorial(0)

def factorialTail(num: Int): Int = {
  require(num >= 0, "Number cannot be negative")

  @tailrec
  def loop(i: Int, acc: Int): Int =
    if (i <= 1) acc else loop(i - 1, acc * i)

  loop(num, 1)
}

factorialTail(5)
factorialTail(0)