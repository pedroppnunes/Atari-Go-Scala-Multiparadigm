
import IO_Utils.Stone.Stone

import java.io.{File, PrintWriter}
import scala.annotation.tailrec
import scala.io.Source
import scala.io.StdIn.readLine
import scala.util.Try

object IO_Utils {
  type Board = List[List[Stone]]
  type Coord2D = (Int, Int)

  object Stone extends Enumeration {
    type Stone = Value
    val Black, White, Empty = Value

    def fromString(s: String): Stone = s match {
      case "Black" => Black
      case "White" => White
      case _ => Empty
    }
  }

  def getUserInput(): String = readLine.trim.toUpperCase
  def getUserInputInt(): Try[Int] = {
    Try(readLine.trim.toUpperCase.toInt)
  }

  def promptRow(): Int = {
    print("Choose Row: ")
    getUserInputInt().getOrElse { println("Invalid option, please choose again"); promptRow()}
  }
  def promptColumn(): Int = {
    print("Choose Column: ")
    getUserInputInt().getOrElse { println("Invalid option, please choose again"); promptColumn()}
  }

  def chooseBoardSize(): Int = {
    print("\nChoose a board size: ")
    getUserInputInt().getOrElse { println("Invalid board size, using the default size: 5"); 5}
  }

  def createBoard(n: Int): Board = {
    val board: List[List[Stone]] = List.fill(n, n)(Stone.Empty)
    board
  }
  def generateCombinations(board: Board): List[Coord2D] = {
    def iterateX(rows: List[List[Stone]], x: Int): List[Coord2D] = rows match {
      case Nil => Nil
      case row :: rest => iterateY(row, x, 0) ::: iterateX(rest, x + 1)
    }
    def iterateY(cols: List[Stone], x: Int, y: Int): List[Coord2D] = cols match {
      case Nil => Nil
      case _ :: rest => (x,y) :: iterateY(rest, x, y + 1)
    }

    iterateX(board, 0)
  }
  def playerColor(): (Stone,Stone) ={
    print("Press 'W' for white or 'B' for black: ")
    @tailrec
    def validateColorChoosing(s: String): String= s match {
      case "W" | "B" => s
      case _ => print("Invalid option, please choose again: ")
        validateColorChoosing(getUserInput())
    }
    val stone = validateColorChoosing(getUserInput())

    stone match {
      case "W" => (Stone.White,Stone.Black)
      case "B" => (Stone.Black,Stone.White)
    }
  }

  def invalidMove(move: Coord2D): Unit = {
    println("Invalid Move: " + move.toString())
  }

  def printGameBoard(board:Board): Unit = {
    board map {x => x map (y => if(y == Stone.Empty) print("- ")
    else if(y == Stone.Black) print("B ")
    else print("W "))
      println()}
    println()
  }

  def printPoints(points:(Int,Int)): Unit = {
    println("Player points: " + points._1 + "\nMachine Points: " + points._2)
  }

  def promptMaxPoints(): Int = {
    print("Choose Captures to Win: ")
    getUserInputInt().getOrElse { println("Invalid option, using the default captures to win: 1"); 1}
  }

  def endGame(winner:String,points:Int): Unit = {
    println("GAME OVER\n" + winner + " Won!\nPoints: " + points)
  }

  def promptUndo(): Boolean = {
    println("Want to undo ? (Y/N)")
    getUserInput().toLowerCase() == "y"
  }


  def readFromFile(file: File): Int = {
    if(!file.exists()){
      val pw = new PrintWriter(file)
      pw.write(5)
      pw.close()
      return MyRandom(5).nextInt._1
    }
    val bufferedSource = Source.fromFile(file)
    val seed = bufferedSource.getLines.next().toInt
    bufferedSource.close
    seed
  }

  def writeToFile(file: String, seed: Int): Unit = {
    val wr = seed.toString
    val pw = new PrintWriter(new File(file))
    pw.write(wr)
    pw.close()
  }

}
