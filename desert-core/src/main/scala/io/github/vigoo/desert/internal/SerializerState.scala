package io.github.vigoo.desert.internal

import io.github.vigoo.desert.internal.SerializerState._

import scala.collection.mutable

final class SerializerState private (
    private var stringsById: mutable.Map[StringId, String],
    private var idsByString: mutable.Map[String, StringId],
    private var refsById: mutable.Map[RefId, AnyRef],
    private var idsByRef: mutable.Map[AnyRef, RefId],
    private var lastStringId: StringId,
    private var lastRefId: RefId
) {
  def getStringById(id: StringId): Option[String] =
    if (stringsById == null) None else stringsById.get(id)

  def getRefById(id: RefId): Option[AnyRef] =
    if (refsById == null) None else refsById.get(id)

  def storeString(value: String): StoreStringResult = {
    if (idsByString == null) {
      stringsById = mutable.Map.empty
      idsByString = mutable.Map.empty
    }
    idsByString.get(value) match {
      case Some(id) => StringAlreadyStored(id)
      case None     =>
        val id    = lastStringId.next
        lastStringId = id
        stringsById += (id    -> value)
        idsByString += (value -> id)
        StringIsNew(id)
    }
  }

  def storeRef(value: AnyRef): StoreRefResult = {
    if (idsByRef == null) {
      refsById = mutable.Map.empty
      idsByRef = mutable.Map.empty
    }
    idsByRef.get(value) match {
      case Some(id) => RefAlreadyStored(id)
      case None     =>
        val id    = lastRefId.next
        lastRefId = id
        refsById += (id    -> value)
        idsByRef += (value -> id)
        RefIsNew(id)
    }
  }

  def toPure: PureSerializerState =
    PureSerializerState(
      stringsById = if (stringsById == null) Map.empty else stringsById.toMap,
      idsByString = if (idsByString == null) Map.empty else idsByString.toMap,
      refsById = if (refsById == null) Map.empty else refsById.toMap,
      idsByRef = if (idsByRef == null) Map.empty else idsByRef.toMap,
      lastStringId = lastStringId,
      lastRefId = lastRefId
    )

  def resetTo(pure: PureSerializerState): Unit = {
    if (pure.stringsById.isEmpty) {
      if (stringsById != null) stringsById.clear()
    } else {
      if (stringsById == null) stringsById = mutable.Map.empty else stringsById.clear()
      stringsById.addAll(pure.stringsById)
    }
    if (pure.idsByString.isEmpty) {
      if (idsByString != null) idsByString.clear()
    } else {
      if (idsByString == null) idsByString = mutable.Map.empty else idsByString.clear()
      idsByString.addAll(pure.idsByString)
    }
    if (pure.refsById.isEmpty) {
      if (refsById != null) refsById.clear()
    } else {
      if (refsById == null) refsById = mutable.Map.empty else refsById.clear()
      refsById.addAll(pure.refsById)
    }
    if (pure.idsByRef.isEmpty) {
      if (idsByRef != null) idsByRef.clear()
    } else {
      if (idsByRef == null) idsByRef = mutable.Map.empty else idsByRef.clear()
      idsByRef.addAll(pure.idsByRef)
    }
    lastStringId = pure.lastStringId
    lastRefId = pure.lastRefId
  }
}
object SerializerState {
  final case class StringId(value: Int) extends AnyVal {
    def next: StringId = StringId(value + 1)
  }

  final case class RefId(value: Int) extends AnyVal {
    def next: RefId = RefId(value + 1)
  }

  def create: SerializerState = new SerializerState(
    stringsById = null,
    idsByString = null,
    refsById = null,
    idsByRef = null,
    lastStringId = StringId(0),
    lastRefId = RefId(0)
  )

  sealed trait StoreStringResult
  final case class StringAlreadyStored(id: StringId) extends StoreStringResult
  final case class StringIsNew(newId: StringId)      extends StoreStringResult

  sealed trait StoreRefResult
  final case class RefAlreadyStored(id: RefId) extends StoreRefResult
  final case class RefIsNew(newId: RefId)      extends StoreRefResult
}
