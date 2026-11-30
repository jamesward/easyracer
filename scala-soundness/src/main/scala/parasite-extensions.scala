import soundness.*
import parasite.{AsyncError, Monitor, Task}

import java.util.concurrent as juc
import scala.annotation.tailrec

extension [ResultType](tasks: Iterable[Task[ResultType]])
  // Unlike `race`, this fails when all the tasks fail, and can be cancelled while it waits:
  // waiting on a `Promise` ignores the interrupt that cancels a task, so it would never stop.
  // The losers are cancelled, and have stopped, by the time this returns.
  def raceAndCancelLosers()(using Monitor, Codicil): ResultType raises AsyncError =
    val results: juc.LinkedBlockingQueue[Option[ResultType]] = juc.LinkedBlockingQueue()
    tasks.each: task =>
      async:
        results.put(try Some(task.await()) catch case _: Exception => None)

    @tailrec def winner(remaining: Int): ResultType =
      if remaining == 0 then abort(AsyncError(AsyncError.Reason.Incomplete))
      else results.take().nn match
        case Some(result) => result
        case None         => winner(remaining - 1)

    try winner(tasks.size)
    finally tasks.each(task => task.cancel())
