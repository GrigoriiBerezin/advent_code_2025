import cats.effect.IOApp.Simple
import cats.effect.kernel.Sync
import cats.effect.std.Console
import cats.effect.{IO, Resource}
import cats.syntax.applicative._

import scala.io.Source

object December01_02 extends Simple {
  private sealed trait Direction
  private case object Left extends Direction
  private case object Right extends Direction
  private case class Step(direction: Direction, movesCount: Int)

  private def parseInstructions[F[_]: Sync](fileName: String): Resource[F, List[Step]] = for {
    fileContent <- Resource.fromAutoCloseable(Sync[F].pure(Source.fromFile(fileName)))
    instructions = fileContent.getLines().map(_.toList).collect {
      case 'R' :: tail => Step(Right, tail.mkString("").toInt)
      case 'L' :: tail => Step(Left, tail.mkString("").toInt)
    }.toList
  } yield instructions

  private def december01(startPosition: Int, rotateLimit: Int)(instructions: List[Step]): Int = {
    case class Acc(position: Int, stopAtZeroCount: Int)

    instructions.foldLeft(Acc(startPosition, 0)) {
      case (acc, Step(Right, movesCount)) =>
        val newPositionPre = acc.position + movesCount
        val newPosition = if (newPositionPre % rotateLimit < 0) rotateLimit + newPositionPre % rotateLimit else newPositionPre % rotateLimit
        val newStopAtZeroCount = acc.stopAtZeroCount + (if (newPosition == 0) 1 else 0) + (movesCount / rotateLimit) + (if (newPosition < acc.position && newPosition != 0 && acc.position != 0) 1 else 0)
        Acc(newPosition, newStopAtZeroCount)
      case (acc, Step(Left, movesCount)) =>
        val newPositionPre = acc.position - movesCount
        val newPosition = if (newPositionPre % rotateLimit < 0) rotateLimit + newPositionPre % rotateLimit else newPositionPre % rotateLimit
        val newStopAtZeroCount = acc.stopAtZeroCount + (if (newPosition == 0) 1 else 0) + (movesCount / rotateLimit) + (if (newPosition > acc.position && newPosition != 0 && acc.position != 0) 1 else 0)
        Acc(newPosition, newStopAtZeroCount)
    }.stopAtZeroCount
  }

  override def run: IO[Unit] = for {
    result <- parseInstructions[IO]("december_01/src/main/resources/task.txt").use(december01(50, 100)(_).pure[IO])
    _ <- Console[IO].println(result)
  } yield result
}
