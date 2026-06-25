
import IO_Utils.{Board, Coord2D, Stone}
import IO_Utils.Stone.Stone

import java.io.File
import scala.annotation.tailrec

object Main {
  def main(args: Array[String]): Unit = {
  }

  private def randomMove(lstOpenCoords: List[Coord2D], rand: MyRandom): (Coord2D, MyRandom) = {
    val (i, r1) = rand.nextInt(lstOpenCoords.length);
    (lstOpenCoords(i), r1)
  }

  private def play(board: Board, player: Stone, coord: Coord2D, lstOpenCoords: List[Coord2D]): (Option[Board], List[Coord2D]) = {
    if (isInvalidMove(board, coord, player)) {
      (None, lstOpenCoords)
    } else {
      val newRow = board(coord._1).updated(coord._2, player)
      val newBoard = board.updated(coord._1, newRow)
      val newList = lstOpenCoords.filterNot(_ == coord)
      (Some(newBoard), newList)
    }
  }

  private def playRandomly(board: Board, r: MyRandom, player: Stone, lstOpenCoords: List[Coord2D], f: (List[Coord2D], MyRandom) => (Coord2D, MyRandom)): (Board, MyRandom, List[Coord2D]) = {
    if(lstOpenCoords.isEmpty)
      return (board,r,List())

    val (coord, r1) = f(lstOpenCoords, r)

    if (isInvalidMove(board, coord, player)) {
      return playRandomly(board, r1, player, lstOpenCoords.filterNot(_ == coord), f)
    }

    val newRow = board(coord._1).updated(coord._2, player)
    val newBoard = board.updated(coord._1, newRow)
    val newList = lstOpenCoords.filterNot(_ == coord)
    (newBoard, r1, newList)
  }


  private def isInvalidMove(board: List[List[Stone]], coord: Coord2D, player: Stone): Boolean = {
    val (x, y) = coord
    val boardSize = board.length
    if (x < 0 || x >= boardSize || y < 0 || y >= boardSize || board(x)(y) != Stone.Empty) return true

    val newRow = board(x).updated(y, player)
    val newBoard = board.updated(x, newRow)

    val (_, capturedCount) = captureGroupStones(newBoard, player)
    if (capturedCount >= 1) {
      return false
    }

    val playerGroup = getGroup(newBoard,List(),coord,player)

    isSurrounded(newBoard,playerGroup)

  }

  private def getGroup(board:Board, visited: List[Coord2D], c: Coord2D, player:Stone): List[Coord2D] = {
    if(visited.contains(c)) return visited
    else {
      val newVisited = visited :+ c
      val around = List((c._1 - 1, c._2), (c._1 + 1, c._2), (c._1, c._2 - 1), (c._1, c._2 + 1)).filter { case (nx, ny) =>
        nx >= 0 && ny >= 0 && nx < board.length && ny < board.length && !newVisited.contains((nx, ny)) && board(nx)(ny) == player
      }

      (around foldRight newVisited)((x, r) => getGroup(board, r, x, player))
    }
  }

  private def getNeighbors(board: Board,c: Coord2D): List[Coord2D] =
    List((c._1 - 1, c._2), (c._1 + 1, c._2), (c._1, c._2 - 1), (c._1, c._2 + 1)).filter { case (nx, ny) =>
      nx >= 0 && nx < board.length && ny >= 0 && ny < board.length
    }

  private def isSurrounded(board:Board, group:List[Coord2D]):Boolean = {
    !group.exists(x => getNeighbors(board,x).exists(n => board(n._1)(n._2) == Stone.Empty))
  }

  private def getOpponentStone(player:Stone): Stone = {
    if(player == Stone.Black)
      Stone.White
    else
      Stone.Black
  }

 private def captureGroupStones(board: Board, player: Stone):(Board, Int) = {
   val opponent = getOpponentStone(player)
   val opponentCords = getPiecesfromPlayer(board,opponent)

   val allGroups = (opponentCords foldRight List[List[Coord2D]]()) { (x,r) =>
     val group = getGroup(board, List(), x, opponent)
     group :: r
   }

   val surroundedGroups = allGroups.filter(group => isSurrounded(board, group))

   val uniqueGroups = uniqueGroup(surroundedGroups)


   val newBoard = (uniqueGroups foldRight board) { (group, r) =>
     (group foldRight r) { (coord, r) =>
       val newRow = r(coord._1).updated(coord._2, Stone.Empty)
       r.updated(coord._1, newRow)
     }
   }

   val points = (uniqueGroups foldRight 0) ((group,r) => group.length + r)

    (newBoard,points)
   }

  private def uniqueGroup(groups: List[List[Coord2D]]): List[List[Coord2D]] = {
    (groups foldRight List[List[Coord2D]]()) ((group, unique) => {
      val sortedGroup = group.sorted
      if (unique.exists(existing => existing.sorted == sortedGroup))
        unique
      else
        sortedGroup :: unique
    })
  }


  private def getPiecesfromPlayer(board:Board, player:Stone): List[Coord2D] = {
    def iterateX(rows: List[List[Stone]], y: Int): List[Coord2D] = rows match {
      case Nil => Nil
      case row :: rest => iterateY(row, 0, y) ::: iterateX(rest, y + 1)
    }
    def iterateY(cols: List[Stone], x: Int, y: Int): List[Coord2D] = cols match {
      case Nil => Nil
      case s :: rest =>
        if (s != player) iterateY(rest, x + 1, y)
        else (y, x) :: iterateY(rest, x + 1, y)
    }
    iterateX(board,0)
  }

  private def applyCaptureIfAny(board: Board, player: Stone, lst:List[Coord2D]): (Board, Int,List[Coord2D]) = {
    val (capturedBoard, capturedPoints) = captureGroupStones(board, player)
    if (capturedPoints > 0) (capturedBoard, capturedPoints,getPiecesfromPlayer(capturedBoard,Stone.Empty))
    else (board, 0,lst)
  }



    private val random = MyRandom(IO_Utils.readFromFile(new File("seed.txt")))
    private val size: Int = IO_Utils.chooseBoardSize()
    private val b: Board = IO_Utils.createBoard(size)
    private val listCords: List[Coord2D] = IO_Utils.generateCombinations(b)
    private val (playerS,machineS): (Stone,Stone) = IO_Utils.playerColor()
    private val points: (Int, Int) = (0,0)
    private val maxPoints: Int = IO_Utils.promptMaxPoints()
    private val timePerPlayMili = 100_000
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

        //Minimax
        //val (boardAfterMachineMove, randAfterMove, newmachineList) =
        // playRandomly(boardAfterPlayerCapture, rand1, machineC, playerList, randomMove)


        //Aqui em vez do random move, podes aumentar a dificuldade, Médio = 1 ou 2 e Dificil = 3 a 5
        val searchDepth = 1
        val (_, bestOptMove, openAfterSim) = AI.minimax(boardAfterPlayerCapture, playerList, machineC, searchDepth, Int.MinValue, Int.MaxValue,maxPoints)

        val (boardAfterMachineMove, randAfterMove, newmachineList) = {
            bestOptMove match {
              case None =>
                playRandomly(boardAfterPlayerCapture, rand1, machineC, playerList, randomMove)
              case Some(mv) =>
                play(boardAfterPlayerCapture, machineC, mv, openAfterSim) match {
                  case (Some(bm), openBm) => (bm, rand1, openBm)
                  case (None, _) =>
                    (boardAfterPlayerCapture, rand1, playerList)
                }
            }
        }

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

  private object AI {

      def minimax(board: Board, open: List[Coord2D], player: Stone, depthRemaining: Int, initialAlpha: Int, initialBeta: Int, totalToWin: Int):(Int, Option[Coord2D], List[Coord2D]) = {
        val opponent = getOpponentStone(player)

        findImmediateWin(board, player, totalToWin) match {
          case Some(winMove) =>
            return (Int.MaxValue, Some(winMove), open)
          case None =>
        }

        findImmediateWin(board, opponent, totalToWin) match {
          case Some(blockMove) =>
            return (Int.MaxValue - 1, Some(blockMove), open)
          case None =>
        }

        if (depthRemaining == 0 || open.isEmpty) {
          val evalScore = evaluate(board, player)
          return (evalScore, None, open)
        }

        @tailrec
        def loop(moves: List[Coord2D], alpha: Int, beta: Int, currentBestValue: Int, currentBestMove: Option[Coord2D], currentBestOpen: List[Coord2D]):(Int, Option[Coord2D], List[Coord2D], Int, Int) = moves match {
          case Nil => (currentBestValue, currentBestMove, currentBestOpen, alpha, beta)
          case move :: remainingMoves =>
            if (alpha >= beta) (currentBestValue, currentBestMove, currentBestOpen, alpha, beta)
            else {
              play(board, player, move, open) match {
                case (Some(boardAfterMove), openAfterMove) =>
                  val (boardAfterCapture, capturedPoints, openAfterCapture) =
                    applyCaptureIfAny(boardAfterMove, player, openAfterMove)

                  val (childValue, _, _) = minimax(boardAfterCapture, openAfterCapture, opponent, depthRemaining - 1, -beta, -alpha, totalToWin)
                  val moveValue = -childValue

                  val (newBestValue, newBestMove, newBestOpen) =
                    if (moveValue > currentBestValue)
                      (moveValue, Some(move), openAfterCapture)
                    else
                      (currentBestValue, currentBestMove, currentBestOpen)

                  val updatedAlpha = math.max(alpha, moveValue)
                  loop(remainingMoves, updatedAlpha, beta, newBestValue, newBestMove, newBestOpen)

                case _ =>
                  loop(remainingMoves, alpha, beta, currentBestValue, currentBestMove, currentBestOpen)
              }
            }
        }

        val (bestValue, bestMoveOpt, bestOpenList, _, _) = loop(open, initialAlpha, initialBeta, Int.MinValue, None, open)

        bestMoveOpt match {
          case Some(_) => (bestValue, bestMoveOpt, bestOpenList)
          case None if open.nonEmpty =>
            val fallbackMove = open.head
            play(board, player, fallbackMove, open) match {
              case (Some(boardAfterFallback), openAfterFallback) =>
                (evaluate(boardAfterFallback, player), Some(fallbackMove), openAfterFallback)
              case _ => (bestValue, None, open)
            }
          case _ => (bestValue, bestMoveOpt, open)
        }
      }

    private def evaluate(board: Board, player: Stone):Int = {
      val opponent = getOpponentStone(player)

      val (playerScore, opponentScore) = calculateMaterial(board, player, opponent) // +1 Ponto por ter peças

      val territoryBonus = countLiberties(board,getPiecesfromPlayer(board, player)) * 2 // +2 Pontos por estar a rodear/perto de uma peça do inimigo

      val captureThreat = getPiecesfromPlayer(board, opponent).map(coord => countLiberties(board,List(coord))).count(_ == 1) * 3 // +3 Pontos por capturar uma peça do inimigo, ou seja, contar as peças que só têm 1 liberdade

      (playerScore - opponentScore) + territoryBonus + captureThreat // (Peças_AI - Peças_Humano) para saber quem tem mais + Peças perto do Humano + possiveis capturas
    }

    private def calculateMaterial(board: Board, player: Stone, opponent: Stone):(Int, Int) = {
      val playerStones = getPiecesfromPlayer(board, player).size
      val opponentStones = getPiecesfromPlayer(board, opponent).size
      (playerStones, opponentStones)
    }

    private def countLiberties(board: Board, group: List[Coord2D]): Int = {
      group.foldRight(0) { (coord, acc) =>
        acc + getNeighbors(board, coord).count { case (x, y) => board(x)(y) == Stone.Empty }
      }
    }

    private def findImmediateWin(board: Board, player: Stone, winThreshold: Int): Option[Coord2D] = {
      val open = getPiecesfromPlayer(board, Stone.Empty)

      @tailrec
      def search(coords: List[Coord2D]): Option[Coord2D] = coords match {
        case Nil => None
        case coord :: rest =>
          play(board, player, coord, Nil) match {
            case (Some(newBoard), _) =>
              val (_, captured) = captureGroupStones(newBoard, player)
              if (captured >= winThreshold) Some(coord)
              else search(rest)
            case _ => search(rest)
          }
      }

      search(open)
    }


  }




}
