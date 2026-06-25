
import Functions.{applyCaptureIfAny, play, playRandomly, randomMove}
import IO_Utils.{Board, Coord2D, Stone}
import IO_Utils.Stone.Stone

import java.io.File
import scala.annotation.tailrec

object Main {
  def main(args: Array[String]): Unit = {
  }

  private val random = MyRandom(IO_Utils.readFromFile(new File("seed.txt")))
  private val size: Int = IO_Utils.chooseBoardSize()
  private val b: Board = IO_Utils.createBoard(size)
  private val listCords: List[Coord2D] = IO_Utils.generateCombinations(b)
  private val (playerS,machineS): (Stone,Stone) = IO_Utils.playerColor()
  private val points: (Int, Int) = (0,0)
  private val maxPoints: Int = IO_Utils.promptMaxPoints()
  private val timePerPlayMili = 10000
  mainLoop(b,listCords,random,playerS,machineS,points,maxPoints,Nil)

  @tailrec
  def mainLoop(board: Board, openCoords: List[Coord2D], rand1: MyRandom, playerC: Stone, machineC: Stone, points: (Int, Int),maxPoints:Int,history: List[(Board,List[Coord2D],MyRandom,(Int,Int))]): Unit = {

    IO_Utils.writeToFile("seed.txt", rand1.seed.toInt)

    if (openCoords.isEmpty) return

    val start = System.currentTimeMillis()

    val row = IO_Utils.promptRow()
    val column = IO_Utils.promptColumn()

    val (newBoard, newOpenCoords) = play(board, playerC, (row, column), openCoords)

    val end = System.currentTimeMillis()

    val elapsed = end - start

    if (elapsed > timePerPlayMili) {
      IO_Utils.endGame("Time out!\nMachine",points._2)
      return;
    }

    newBoard match {
      case None =>
        IO_Utils.invalidMove((row, column))
        mainLoop(board, openCoords, rand1, playerC, machineC, points,maxPoints,history)
      case Some(newBoard) =>
        val newHistory = (board,openCoords,rand1,points) :: history

        val (boardAfterPlayerCapture, playerPoints, playerList) = applyCaptureIfAny(newBoard, playerC, newOpenCoords)

        if (playerList.isEmpty) return

        val (boardAfterMachineMove, randAfterMove, newmachineList) =
          playRandomly(boardAfterPlayerCapture, rand1, machineC, playerList, randomMove)

        val (boardAfterMachineCapture, machinePoints, machineList) = applyCaptureIfAny(boardAfterMachineMove, machineC,newmachineList)

        val (playerP,machineP) = (points._1+playerPoints,points._2+machinePoints)

        IO_Utils.printGameBoard(boardAfterMachineCapture)
        IO_Utils.printPoints((playerP, machineP))

        if(newHistory != Nil && IO_Utils.promptUndo()){
          val (oldBoard,oldList,oldRand,oldPoints) = newHistory.head
          IO_Utils.printGameBoard(oldBoard)
          IO_Utils.printPoints((oldPoints._1, oldPoints._2))
          mainLoop(oldBoard,oldList,oldRand,playerC,machineC,oldPoints,maxPoints,newHistory.tail)
        } else {

          if (playerP >= maxPoints) {
            IO_Utils.endGame("Player", playerP)
            return;
          } else if (machineP >= maxPoints) {
            IO_Utils.endGame("Machine", machineP)
            return;
          }

          mainLoop(boardAfterMachineCapture, machineList, randAfterMove, playerC, machineC, (playerP, machineP), maxPoints, newHistory)
        }
    }
  }



}