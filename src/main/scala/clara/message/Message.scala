package clara.message

sealed trait MessageLevel

object MessageLevel {
  case object Error extends MessageLevel
  case object Warning extends MessageLevel
}

sealed trait Message {
  def level: MessageLevel
}

object Message {
  case class Source(level: MessageLevel, message: PosMessage) extends Message
  case class General(level: MessageLevel, message: String) extends Message
}
