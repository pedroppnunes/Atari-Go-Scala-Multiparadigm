import javafx.fxml.FXML
import javafx.scene.control.{Button, ChoiceBox, Label, TextField}
import IO_Utils.Stone.{Black, Empty, Stone, White}
import IO_Utils.{Board, Coord2D, Stone}
import Functions.{applyCaptureIfAny, play, playRandomly, randomMove}
import javafx.application.Platform

import java.util.{Timer, TimerTask}
import java.io.File
import scala.annotation.tailrec

class Controller {
  @FXML var cell00: Button = _;@FXML var cell01: Button = _;@FXML var cell02: Button = _;@FXML var cell03: Button = _;@FXML var cell04: Button = _;
  @FXML var cell10: Button = _;@FXML var cell11: Button = _;@FXML var cell12: Button = _;@FXML var cell13: Button = _;@FXML var cell14: Button = _;
  @FXML var cell20: Button = _;@FXML var cell21: Button = _;@FXML var cell22: Button = _;@FXML var cell23: Button = _;@FXML var cell24: Button = _;
  @FXML var cell30: Button = _;@FXML var cell31: Button = _;@FXML var cell32: Button = _;@FXML var cell33: Button = _;@FXML var cell34: Button = _;
  @FXML var cell40: Button = _;@FXML var cell41: Button = _;@FXML var cell42: Button = _;@FXML var cell43: Button = _;@FXML var cell44: Button = _;

  @FXML var PlayerPoints: Label = _
  @FXML var MachinePoints: Label = _
  @FXML var Status: Label = _
  @FXML var ptsWin: Label = _
  @FXML var Undo: Button = _
  @FXML var Reset: Button = _

  @FXML var difficultySelect: ChoiceBox[String] = _
  @FXML var colorSelect: ChoiceBox[String] = _
  @FXML var timeChoice: ChoiceBox[Int] = _
  @FXML var pointsSelect: TextField = _
  @FXML var startButton: Button = _
  @FXML var timerRemaining: Label = _


  val black = "-fx-background-radius: 50; -fx-background-color: #000000; -fx-text-fill: white;"
  val white   = "-fx-background-radius: 50; -fx-background-color: #FFFFFF; -fx-text-fill: black;"
  val gray   = "-fx-background-radius: 50; -fx-background-color: gray; -fx-text-fill: black;"

  private var random = MyRandom(IO_Utils.readFromFile(new File("seed.txt")))
  private val size: Int = 5
  private var b: Board = IO_Utils.createBoard(size)
  private var listCords: List[Coord2D] = IO_Utils.generateCombinations(b)
  private var (playerS,machineS): (Stone,Stone) = (Stone.Empty, Stone.Empty)
  private var points: (Int, Int) = (0,0)
  private var maxPoints: Int = 5
  private var timePerMove = 10
  private var currentTime = timePerMove
  private var history: List[(Board,List[Coord2D],MyRandom,(Int,Int))] = Nil
  private var difficulty: String = ""
  private var searchDepth: Int = 1

  var timer = new Timer()

  @FXML
  def initialize(): Unit = {
    startButton.setDisable(false)
    Undo.setDisable(true)
    Reset.setDisable(true)
    Status.setText("Select options to start the game.")


    colorSelect.getItems.addAll("Black", "White")
    difficultySelect.getItems.addAll("Easy", "Medium", "Hard")
    timeChoice.getItems.addAll(10,20,30,40,50,60)


    startButton.setOnMouseClicked(_ => startGame())
  }

  def startGame(): Unit = {

    startButton.setDisable(true)
    Undo.setDisable(false)
    Reset.setDisable(false)
    colorSelect.setDisable(true)
    difficultySelect.setDisable(true)
    pointsSelect.setDisable(true)
    timeChoice.setDisable(true)
    armAllButtons(0,0)
    Status.setText("Good luck...")

    val cor = colorSelect.getValue

    cor match{
      case "Black" => playerS = Stone.Black
      case _ => playerS = Stone.White
    }
    machineS = if (playerS == Stone.Black) Stone.White else Stone.Black



    difficulty = difficultySelect.getValue

    difficulty match{
      case "Easy" => searchDepth = 0

      case "Medium" => searchDepth = 3;

      case "Hard" => searchDepth = 1;

    }



    val aux = pointsSelect.getText
    val isValid = aux.toIntOption match {
      case Some(n) if n >= 5 && n <= 50 => true
      case _ => false
    }
    if(isValid){ maxPoints = aux.toInt;  ptsWin.setText("Points to win: " + aux.toInt)}

    timePerMove = timeChoice.getValue

    setupButtons(0, 0)
    Undo.setOnMouseClicked(_ => undoMove())
    Reset.setOnMouseClicked(_ => resetGame())

    updateUI(0, 0)
    Status.setText(s"Your color: ${if (playerS == Black) "Black" else "White"}")

    startTimer()
  }

  @tailrec
  private def setupButtons(row: Int, col: Int): Unit = {
    if (row >= size) ()
    else if (col >= size) setupButtons(row + 1, 0)
    else {
      getButton(row, col).setText("Empty")
      getButton(row, col).setOnMouseClicked( _ => handleMove(row, col))
      getButton(row, col)
      setupButtons(row, col + 1)
    }
  }


  private def handleMove(row: Int, col: Int): Unit = {


    val (newBoardOpt, newOpenCoords) = play(b, playerS, (row, col), listCords)

    newBoardOpt match {
      case None =>
        Status.setText("Invalid move! Try again.")
      case Some(newBoard) =>

        history = (b, listCords, random, points) :: history
        val (boardAfterPlayerCapture, playerPoints, playerList) = applyCaptureIfAny(newBoard, playerS, newOpenCoords)
        points = (points._1 + playerPoints, points._2)


        if (playerList.nonEmpty) {

          if( searchDepth == 0) {
            val (boardAfterMachineMove, randAfterMove, machineList) = playRandomly(boardAfterPlayerCapture, random, machineS, playerList, randomMove)
            val (boardAfterMachineCapture, machinePoints, finalList) = applyCaptureIfAny(boardAfterMachineMove, machineS, machineList)
            b = boardAfterMachineCapture
            listCords = finalList
            random = randAfterMove
            points = (points._1, points._2 + machinePoints)
          }
          else {
            val (_, bestOptMove, openAfterSim) = AI.minimax(boardAfterPlayerCapture, playerList, machineS, searchDepth, Int.MinValue, Int.MaxValue, maxPoints)

            val (boardAfterMachineMove, randAfterMove, newmachineList) = {
              bestOptMove match {
                case None =>
                  playRandomly(boardAfterPlayerCapture, random, machineS, playerList, randomMove)
                case Some(mv) =>
                  play(boardAfterPlayerCapture, machineS, mv, openAfterSim) match {
                    case (Some(bm), openBm) => (bm, random, openBm)
                    case (None, _) =>
                      (boardAfterPlayerCapture, random, playerList)
                  }
              }
            }
            val (boardAfterMachineCapture, machinePoints, finalList) = applyCaptureIfAny(boardAfterMachineMove, machineS,newmachineList)
            b = boardAfterMachineCapture
            listCords = finalList
            random = randAfterMove
            points = (points._1, points._2 + machinePoints)
          }
        }
        else {
          b = boardAfterPlayerCapture
          listCords = playerList
        }

        if (points._1 >= maxPoints) {
          Status.setText(s"You win! ${points._1}-${points._2}")
          IO_Utils.writeToFile("seed.txt", random.seed.toInt)
          disableAllButtons(0, 0)
          Undo.setDisable(true)
          stopTimer()
        } else if (points._2 >= maxPoints) {
          Status.setText(s"Machine wins! ${points._2}-${points._1}")
          IO_Utils.writeToFile("seed.txt", random.seed.toInt)
          disableAllButtons(0, 0)
          Undo.setDisable(true)
          stopTimer()
        } else if (listCords.isEmpty) {
          Status.setText(s"Game over! ${if (points._1 > points._2) "You win!" else "Machine wins!"}")
          IO_Utils.writeToFile("seed.txt", random.seed.toInt)
          disableAllButtons(0, 0)
          Undo.setDisable(true)
          stopTimer()
        }

        updatePointsUI()
        updateUI(0, 0)

        startTimer()
    }
  }

  @tailrec
  private def updateUI(row: Int, col: Int): Unit = {
    if (row >= size) ()
    else if (col >= size) updateUI(row + 1, 0)
    else {
      val button = getButton(row, col)
      b(row)(col) match {
        case Stone.Black =>
          button.setStyle(black)
          button.setText("")
        case Stone.White =>
          button.setStyle(white)
          button.setText("")
        case Stone.Empty =>
          button.setStyle(gray)
          button.setText("")
      }
      updateUI(row, col + 1)
    }
  }

  private def getButton(row: Int, col: Int): Button = {
    (row, col) match {
      case (0, 0) => cell00
      case (0, 1) => cell01
      case (0, 2) => cell02
      case (0, 3) => cell03
      case (0, 4) => cell04
      case (1, 0) => cell10
      case (1, 1) => cell11
      case (1, 2) => cell12
      case (1, 3) => cell13
      case (1, 4) => cell14
      case (2, 0) => cell20
      case (2, 1) => cell21
      case (2, 2) => cell22
      case (2, 3) => cell23
      case (2, 4) => cell24
      case (3, 0) => cell30
      case (3, 1) => cell31
      case (3, 2) => cell32
      case (3, 3) => cell33
      case (3, 4) => cell34
      case (4, 0) => cell40
      case (4, 1) => cell41
      case (4, 2) => cell42
      case (4, 3) => cell43
      case (4, 4) => cell44
    }
  }

  private def undoMove(): Unit = {
    if (history.nonEmpty) {
      val (oldBoard, oldOpenCoords, oldRandom, oldPoints) = history.head
      b = oldBoard
      listCords = oldOpenCoords
      random = oldRandom
      points = oldPoints
      history = history.tail
      updateUI(0, 0)
      Status.setText("Move undone")
    }
  }

  private def resetGame(): Unit ={
    stopTimer()

    disableAllButtons(0,0)
    Undo.setDisable(true)
    Reset.setDisable(true)

    startButton.setDisable(false)
    colorSelect.setDisable(false)
    difficultySelect.setDisable(false)
    pointsSelect.setDisable(false)


    b = IO_Utils.createBoard(size)
    history = Nil
    listCords = IO_Utils.generateCombinations(b)
    points = (0,0)
    updatePointsUI()
    Status.setText("Game reseted")
  }

  private def updatePointsUI(): Unit = {
    PlayerPoints.setText(s"Player: ${points._1}")
    MachinePoints.setText(s"Machine: ${points._2}")
  }

  @tailrec
  private def disableAllButtons(row: Int, col: Int): Unit = {
    if (row >= size) ()
    else if (col >= size) disableAllButtons(row + 1, 0)
    else {
      getButton(row, col).setDisable(true)
      disableAllButtons(row, col + 1)
    }
  }

  @tailrec
  private def armAllButtons(row: Int, col: Int): Unit = {
    if (row >= size) ()
    else if (col >= size) armAllButtons(row + 1, 0)
    else {
      getButton(row, col).setDisable(false)
      armAllButtons(row, col + 1)
    }
  }

  private def gameOver(): Unit = {
    stopTimer()

    Status.setText("You runned out of time, Game Over!!!")
    IO_Utils.writeToFile("seed.txt", random.seed.toInt)
    disableAllButtons(0, 0)
    Undo.setDisable(true)
  }

  private def startTimer(): Unit = {
    stopTimer()
    currentTime = timePerMove + 1
    timer = new Timer()

    val newTask = new TimerTask {
      def run(): Unit = {
        currentTime -= 1
        if (currentTime <= 0) {
          Platform.runLater(() => {
            timerRemaining.setText("Time Remaining: 0")
            gameOver()
          })
        } else {
          Platform.runLater(() => {
            timerRemaining.setText(s"Time Remaining: $currentTime")
          })
        }
      }
    }

    timer.scheduleAtFixedRate(newTask, 1000, 1000)
  }

  private def stopTimer(): Unit = {
    timer.cancel()
    timer.purge()
  }

}
