

object Lab05Ex1{
  // 1-)ADT(Algebraic Data Type)
  //sesaled demek Bu türü sadece aynı dosya içinde genişletebilirsin
  sealed trait TrafficLight //trait arayüz / soyut tip gibi düşünebilirsin,Tüm trafik ışıkları bu türden olacak demek.
  case object Red extends TrafficLight
  case object Yellow extends TrafficLight
  case object Green extends TrafficLight

  //2-) Pure function with pattern matching
  def trafficAction(light: TrafficLight):String = light match {
    case Red => "Stop!"
    case Yellow => "Slow Down"
    case Green =>"Go!"
  }
  //3-)Tiny self-checks (will throw if something is wrong)
  def selfTest(): Unit={ // assert koşul doğruysa yapıştır değilse hata ver demektir
    assert(trafficAction(Red)== "Stop!")
    assert(trafficAction(Yellow)== "Slow Down")
    assert(trafficAction(Green)== "Go!")
  }
  // test etmek için
  def main(args: Array[String]): Unit = {
    selfTest()
    val sampleTest: List[TrafficLight]= List(Red,Yellow,Green)
    sampleTest.foreach(l =>println(s"$l -> ${trafficAction(l)}"))
  }
}

//Exercise 2
object Lab05Ex2 {
  sealed trait IntTree

  case object Empty extends IntTree

  case class Node(value: Int, left: IntTree, right: IntTree) extends IntTree

  def sum(tree: IntTree): Int = tree match {
    case Empty => 0
    case Node(v, left, right) => v + sum(left) + sum(right)
  }
    val t0: IntTree = Empty
    val t1: IntTree = Node(5, Empty, Empty)
    val t2: IntTree = Node(1, Node(2, Empty, Empty), Node(3, Empty, Empty))

    def printTree(tree: IntTree,indent:String= ""):Unit= tree match {
      case Empty => println(indent + "∅") // ekranda boşluk bırakır indent yazınca
      case Node(v, left, right) =>
        println(indent + v)
        printTree(left, indent + "  ")
        printTree(right, indent + "  ")
    }
  def selfTest2(): Unit = {
    val t2: IntTree = Node(1, Node(2, Empty, Empty), Node(3, Empty, Empty))
    val t1: IntTree = Node(5, Empty, Empty)
    val t0: IntTree = Empty

    println("Tree structure:")
    printTree(t2)
    printTree(t1)
    printTree(t0)
    println(s"Sum = ${sum(t2)}")
    println(s"Sum = ${sum(t1)}")
    println(s"Sum = ${sum(t0)}")
  }
  def main(args: Array[String]): Unit = selfTest2()
}

//Exercise 3
//Same tree ADT but with: maxDepth, isBalanced, transformTree.
//maxDepth: bir ağacın derinliğini (yüksekliğini) hesaplar,Yani kökten en aşağıya kadar kaç seviye var onu bulur
//isBalanced:Bir ağaç dengeli (balanced) demek,her düğümün sol ve sağ alt ağaçlarının derinliği en fazla 1 fark ediyorsa
// dengelidir,Yani sol taraf çok uzun, sağ taraf çok kısa olursa dengesiz olur olmaz blanaced demke
//transformTree:mesela ağaçtaki değerleri 2 iyle çarp diyoruz hepsini çarpıyor gibi(kısacası ağaçtaki değerleri dengeli
// şekilde eşit olacak şekilde değiştirir)
object Lab05Ex3 {
  sealed trait Tree[+A]

  case object Nil extends Tree[Nothing]

  case class Branch[+A](value: A, left: Tree[A], right: Tree[A]) extends Tree[A]

  def maxDepth[A](t: Tree[A]): Int = t match {
    case Nil => 0
    case Branch(_, l, r) => 1 + math.max(maxDepth(l), maxDepth(r))
  }

  def isBalanced[A](t: Tree[A]): Boolean = {
    def go(x: Tree[A]): (Boolean, Int) = x match {
      case Nil => (true, 0)
      case Branch(_, l, r) =>
        val (bl, dl) = go(l)
        val (br, dr) = go(r)
        val ok = bl && br && (math.abs(dl - dr) <= 1)
        (ok, 1 + math.max(dl, dr))
    }

    go(t)._1
  }

  def transformTree[A, B](t: Tree[A])(f: A => B): Tree[B] = t match {
    case Nil => Nil
    case Branch(v, l, r) => Branch(f(v), transformTree(l)(f), transformTree(r)(f))
  }
  //f(v) =kök değeri dönüştür
  //transformTree(l)(f) = sol alt ağacı dönüştür
  //transformTree(r)(f) = sağ alt ağacı dönüştür

  // Examples for testing
  val tree1: Tree[Int] = Branch(1, Branch(2, Nil, Nil), Branch(3, Nil, Nil))
  val unbalancedTree: Tree[Int] = Branch(1, Branch(2, Branch(3, Nil, Nil), Nil), Nil)

  // Helper print function
  def printTree[A](t: Tree[A], indent: String = ""): Unit = t match {
    case Nil => println(indent + "∅")
    case Branch(v, l, r) =>
      println(indent + v)
      printTree(l, indent + "  ")
      printTree(r, indent + "  ")
  }
  // Main method for quick testing
  def main(args: Array[String]): Unit = {
    println("Tree 1 structure:")
    printTree(tree1)
    println(s"maxDepth(tree1) = ${maxDepth(tree1)}")
    println(s"isBalanced(tree1) = ${isBalanced(tree1)}")

    println("\nUnbalanced Tree:")
    printTree(unbalancedTree)
    println(s"maxDepth(unbalancedTree) = ${maxDepth(unbalancedTree)}")
    println(s"isBalanced(unbalancedTree) = ${isBalanced(unbalancedTree)}")

    val doubledTree = transformTree(tree1)(_ * 2)
    println("\nTransformed Tree (x2):")
    printTree(doubledTree)
  }
}

//exercise 4
// A linked list ADT with methods: length, map, reverse, filter, toList, contains, zipWith
//filter:Sadece belirli koşulu sağlayan elemanları tutar.
//length:Listenin uzunluğunu (eleman sayısını) bulur
//map: Listedeki her eleman üzerine bir fonksiyon uygular.ve yeni bir liste döndürür
//reverse:Listeyi tersine çevirir
//toList:Kendi tanımladığımız LinkedList’i, Scala’nın normal List türüne dönüştürür
//contains: Listede belirli bir değer var mı? kontrol eder
//zipWith:İki listeyi birleştirir, aynı konumdaki elemanlara bir fonksiyon uygular
object Lab05Ex4 {
  // Immutable linked list (own implementation, not Scala's List)
  sealed trait LinkedList[+A]

  case object LNil extends LinkedList[Nothing]

  case class Cons[+A](head: A, tail: LinkedList[A]) extends LinkedList[A]

  // 1) length
  def length[A](xs: LinkedList[A]): Int = {
    @annotation.tailrec
    def loop(cur: LinkedList[A], acc: Int): Int = cur match {
      case LNil => acc
      case Cons(_, t) => loop(t, acc + 1)
    }

    loop(xs, 0)
  }

  // 2) map
  def map[A, B](xs: LinkedList[A])(f: A => B): LinkedList[B] = xs match {
    case LNil => LNil
    case Cons(h, t) => Cons(f(h), map(t)(f))
  }

  // 3) reverse (tail-rec, O(n))
  def reverse[A](xs: LinkedList[A]): LinkedList[A] = {
    @annotation.tailrec
    def loop(cur: LinkedList[A], acc: LinkedList[A]): LinkedList[A] = cur match {
      case LNil => acc
      case Cons(h, t) => loop(t, Cons(h, acc))
    }

    loop(xs, LNil)
  }

  // 4) filter
  def filter[A](xs: LinkedList[A])(p: A => Boolean): LinkedList[A] = xs match {
    case LNil => LNil
    case Cons(h, t) => if (p(h)) Cons(h, filter(t)(p)) else filter(t)(p)
  }

  // 5) toList (convert to Scala's List)
  def toList[A](xs: LinkedList[A]): List[A] = {
    @annotation.tailrec
    def loop(cur: LinkedList[A], acc: List[A]): List[A] = cur match {
      case LNil => acc.reverse
      case Cons(h, t) => loop(t, h :: acc)
    }

    loop(xs, Nil)
  }

  // 6) contains
  def contains[A](xs: LinkedList[A], target: A): Boolean = {
    @annotation.tailrec
    def loop(cur: LinkedList[A]): Boolean = cur match {
      case LNil => false
      case Cons(h, t) => if (h == target) true else loop(t)
    }

    loop(xs)
  }

  // 7) zipWith — combine two lists with a function
  def zipWith[A, B, C](xs: LinkedList[A], ys: LinkedList[B])(f: (A, B) => C): LinkedList[C] = (xs, ys) match {
    case (Cons(h1, t1), Cons(h2, t2)) => Cons(f(h1, h2), zipWith(t1, t2)(f))
    case _ => LNil
  }
  //helpers
  def fromList[A](ls:List[A]): LinkedList[A] = ls match {
    case Nil => LNil
    case h::t => Cons(h,fromList(t))
  }
  def show[A](xs: LinkedList[A]): String = xs match {
    case LNil => "LNil"
    case Cons(h,t) => s"Cons($h, ${show(t)})"
  }
  //test
  val xs: LinkedList[Int] = fromList(List(1,2,3,4))
  val ys: LinkedList[Int] = fromList(List(10, 20, 30))
  val zs: LinkedList[Int] = fromList(Nil)

  def selfTest(): Unit = {
    // length
    assert(length(xs) == 4)
    assert(length(zs) == 0)

    // map
    val doubled = map(xs)(_ * 2)
    assert(toList(doubled) == List(2, 4, 6, 8))

    // reverse
    assert(toList(reverse(xs)) == List(4, 3, 2, 1))

    // filter (keep even)
    assert(toList(filter(xs)(_ % 2 == 0)) == List(2, 4))

    // contains
    assert(contains(xs, 3))
    assert(!contains(xs, 99))

    // zipWith (shorter list stops)
    val summed = zipWith(xs, ys)(_ + _)
    assert(toList(summed) == List(11, 22, 33))
  }

  def main(args: Array[String]): Unit = {
    selfTest()
    println("xs        = " + show(xs))
    println("map *2    = " + show(map(xs)(_ * 2)))
    println("reverse   = " + show(reverse(xs)))
    println("filter ev = " + show(filter(xs)(_ % 2 == 0)))
    println("contains3 = " + contains(xs, 3))
    println("zipWith + = " + show(zipWith(xs, ys)(_ + _)))
    println("toList(xs)= " + toList(xs))
  }
}