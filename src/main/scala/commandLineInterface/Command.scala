package function_programming_0.commandLineInterface

import function_programming_0.io.IO
import java.nio.file.Path

object Command {
  def run(configPath: Path): IO[Unit] = new Menu(configPath).run()
}

