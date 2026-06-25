import Functions.{applyCaptureIfAny, captureGroupStones, getNeighbors, getOpponentStone, getPiecesfromPlayer, play}
import IO_Utils.Stone.Stone
import IO_Utils.{Board, Coord2D, Stone}

import scala.annotation.tailrec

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