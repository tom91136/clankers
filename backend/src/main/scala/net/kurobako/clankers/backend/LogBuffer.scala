package net.kurobako.clankers.backend

import java.util.concurrent.atomic.AtomicReference
import net.kurobako.clankers.shared.LogEntry
import scribe.LogRecord
import scribe.Logger
import scribe.handler.LogHandler

class LogBuffer(capacity: Int = LogEntry.Retained) extends LogHandler {

  private val buffer = AtomicReference(Vector.empty[LogEntry])

  override def log(record: LogRecord): Unit = {
    val entry = LogEntry(record.timeStamp, record.level.name, record.logOutput.plainText)
    val _     = buffer.updateAndGet(entries => (entries :+ entry).takeRight(capacity))
  }

  def entries(limit: Option[Int], sinceMs: Option[Long] = None): List[LogEntry] = {
    val all    = buffer.get
    val recent = sinceMs.fold(all)(since => all.dropWhile(_.epochMs < since))
    limit.fold(recent)(recent.takeRight(_)).toList
  }

  def install(): Unit = {
    val _ = Logger.root.withHandler(this).replace()
  }
}
