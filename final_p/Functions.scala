import IO_Utils.{Board, Coord2D, Stone}
import IO_Utils.Stone.Stone

import java.io.File
import scala.annotation.tailrec


object Functions {
  def randomMove(lstOpenCoords: List[Coord2D], rand: MyRandom): (Coord2D, MyRandom) = {
    val (i, r1) = rand.nextIntt(lstOpenCoords.length)
    (lstOpenCoords(i), r1)
  }

  def play(board: Board, player: Stone, coord: Coord2D, lstOpenCoords: List[Coord2D]): (Option[Board], List[Coord2D]) = {
    if (isInvalidMove(board, coord, player)) {
      (None, lstOpenCoords)
    } else {
      val newRow = board(coord._1).updated(coord._2, player)
      val newBoard = board.updated(coord._1, newRow)
      val newList = lstOpenCoords.filterNot(_ == coord)
      (Some(newBoard), newList)
    }
  }

  def playRandomly(board: Board, r: MyRandom, player: Stone, lstOpenCoords: List[Coord2D], f: (List[Coord2D], MyRandom) => (Coord2D, MyRandom)): (Board, MyRandom, List[Coord2D]) = {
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


  def isInvalidMove(board: List[List[Stone]], coord: Coord2D, player: Stone): Boolean = {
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

  def getGroup(board:Board, visited: List[Coord2D], c: Coord2D, player:Stone): List[Coord2D] = {
    if(visited.contains(c)) return visited
    else {
      val newVisited = visited :+ c
      val around = List((c._1 - 1, c._2), (c._1 + 1, c._2), (c._1, c._2 - 1), (c._1, c._2 + 1)).filter { case (nx, ny) =>
        nx >= 0 && ny >= 0 && nx < board.length && ny < board.length && !newVisited.contains((nx, ny)) && board(nx)(ny) == player
      }

      (around foldRight newVisited)((x, r) => getGroup(board, r, x, player))
    }
  }


  def getNeighbors(board:Board, c: Coord2D): List[Coord2D] = {
    List((c._1 - 1, c._2), (c._1 + 1, c._2), (c._1, c._2 - 1), (c._1, c._2 + 1)).filter { case (nx, ny) =>
      nx >= 0 && nx < board.length && ny >= 0 && ny < board.length
    }
  }

  def isSurrounded(board:Board, group:List[Coord2D]):Boolean = {
    !group.exists(x => getNeighbors(board,x).exists(n => board(n._1)(n._2) == Stone.Empty))
  }


  def getOpponentStone(player:Stone): Stone = {
    if(player == Stone.Black)
      Stone.White
    else
      Stone.Black
  }

  def captureGroupStones(board: Board, player: Stone):(Board, Int) = {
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

  def uniqueGroup(groups: List[List[Coord2D]]): List[List[Coord2D]] = {
    (groups foldRight List[List[Coord2D]]()) ((group, unique) => {
      val sortedGroup = group.sorted
      if (unique.exists(existing => existing.sorted == sortedGroup))
        unique
      else
        sortedGroup :: unique
    })
  }


  def getPiecesfromPlayer(board:Board, player:Stone): List[Coord2D] = {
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

  def applyCaptureIfAny(board: Board, player: Stone, lst:List[Coord2D]): (Board, Int,List[Coord2D]) = {
    val (capturedBoard, capturedPoints) = captureGroupStones(board, player)
    if (capturedPoints > 0) (capturedBoard, capturedPoints,getPiecesfromPlayer(capturedBoard,Stone.Empty))
    else (board, 0,lst)
  }
}
