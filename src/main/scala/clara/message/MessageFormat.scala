package clara.message

import clara.util.Safe._

object MessageFormat {
  def compact(message: Message): String = {
    val levelName = message.level match {
      case MessageLevel.Error => "error"
      case MessageLevel.Warning => "warning"
    }

    message match {
      case Message.Source(_, PosMessage(pos, text)) => safe"$levelName: ${pos.humanFormat}: $text"
      case Message.General(_, text) => safe"$levelName: $text"
    }
  }
}
