import javafx.application.Application
import javafx.fxml.FXMLLoader
import javafx.scene.{Parent, Scene}
import javafx.stage.Stage

class RunApp extends Application {
  override def start(primaryStage: Stage): Unit = {
    primaryStage.setTitle("Atari Go")
    primaryStage.setMinWidth(300);
    primaryStage.setMinHeight(400);
    val fxmlLoader =
      new FXMLLoader(getClass.getResource("/Controller.fxml"))
    val mainViewRoot: Parent = fxmlLoader.load()
    val scene = new Scene(mainViewRoot)
    primaryStage.setScene(scene)
    primaryStage.show()
  }
}

object FxApp {
  def main(args: Array[String]): Unit = {
    Application.launch(classOf[RunApp], args: _*)
  }
}
