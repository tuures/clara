package clara.analyzer.impl

import clara.util.Safe._

import clara.ast.Pos
import clara.message.PosMessage
import clara.asg.{DefId, Namespace, NsId, TypeConId, TypeCons}
import clara.asg.Types.Type
import clara.asg.TypeCons.TypeCon
import clara.asg.Attributes.MethodAttributes


sealed trait EnvValueEntry {
  def defId: DefId
}
case class EnvDeclaredValue(defId: DefId, definedInNs: Seq[String], definedAt: Pos) extends EnvValueEntry
case class EnvValue(typ: Type, defId: DefId, definedInNs: Seq[String], definedAt: Pos) extends EnvValueEntry
case class EnvConstructor(con: TypeCons.WrapperTypeCon, typ: Type, defId: DefId) extends EnvValueEntry
case class EnvNamespaceRef(namespace: NsId, defId: DefId) extends EnvValueEntry

sealed trait EnvTypeEntry {
  def defId: DefId
}
case class EnvTypeCon(con: TypeCon, defId: DefId) extends EnvTypeEntry
case class EnvNamespace(namespace: NsId, defId: DefId, definedAt: Pos) extends EnvTypeEntry
case class EnvCompanion(con: TypeCon, namespace: NsId, defId: DefId) extends EnvTypeEntry
case class EnvMethod(
  attributes: MethodAttributes,
  sectionTypeParams: Seq[TypeCons.ParamCon],
  targetType: Type,
  typ: Type,
  defId: DefId,
  definedInNs: Seq[String],
)

case class BlockScope(values: Namespace[EnvValueEntry], types: Namespace[EnvTypeEntry])

object BlockScope {
  def empty: BlockScope = BlockScope(Namespace.empty, Namespace.empty)
}

case class InNamespace(nsPath: Seq[String], nsId: NsId, companionOf: Option[TypeCon])

case class Env(
  parent: BlockScope,
  local: BlockScope,
  private val methods: UniqInfo[TypeConId, Namespace[EnvMethod]],
  private val namespaces: UniqInfo[NsId, BlockScope],
  private val inNs: Option[InNamespace],
  // see allowForwardReferences
  private val forwardReferable: Set[DefId],
  private val signatures: UniqInfo[DefId, Type],
) {
  def nsPath: Seq[String] = inNs.fold(Seq.empty[String])(_.nsPath)

  // scopes
  def startNestedScope: Env = this.copy(
    parent = BlockScope(
      values = parent.values.mergeShadowingEverything(local.values),
      types = parent.types.mergeShadowingEverything(local.types),
    ),
    local = BlockScope.empty,
    inNs = None,
  )
  // the body of a namespace, entered in each pass of its scope: its members so far (none in the names pass) are the
  // local scope, so they're reachable unqualified and the pass adds to them
  def enterNamespace(name: String, nsId: NsId): Env = {
    val companionOf = local.types.get(name).collect { case EnvCompanion(con, `nsId`, _) => con }

    startNestedScope.copy(local = namespaceMembers(nsId), inNs = Some(InNamespace(nsPath :+ name, nsId, companionOf)))
  }
  // back from the body of a namespace entered from this env: keeps the members the pass added and the namespaces the
  // pass added or updated (e.g. nested ones), the namespaces of the body env are the newer version of this env's
  def leaveNamespace(bodyEnv: Env): Env =
    this.copy(namespaces = bodyEnv.namespaces, signatures = bodyEnv.signatures, methods = bodyEnv.methods)
  def leaveMethodSection(sectionEnv: Env): Env = this.copy(methods = sectionEnv.methods)
  // the declared values that the value expressions analyzed with this env can refer to before their definitions
  def allowForwardReferences(defIds: Set[DefId]): Env = this.copy(forwardReferable = forwardReferable ++ defIds)
  def isForwardReferable(defId: DefId): Boolean = forwardReferable(defId)

  // adding names
  def addValue(name: String, typ: Type, pos: Pos, defId: DefId = DefId()): An[Env] =
    addValueEntry(name, EnvValue(typ, defId, nsPath, pos), pos)
  def declareValue(name: String, pos: Pos, defId: DefId): An[Env] = addValueEntry(name, EnvDeclaredValue(defId, nsPath, pos), pos)
  // the type annotation of a single typed value def, see TypesPass.signature
  def addSignature(defId: DefId, signature: Type): Env = this.copy(signatures = signatures.addOrModify((defId, signature)))
  def signature(defId: DefId): Option[Type] = signatures.get(defId)
  // the value of a declaration whose name is still declared by it, not a duplicate's or one already defined
  def defineValue(name: String, defId: DefId, typ: Type, pos: Pos): Env = local.values.get(name) match {
    case Some(EnvDeclaredValue(`defId`, _, _)) => withLocalValues(local.values.addOrModify((name, EnvValue(typ, defId, nsPath, pos))))
    case _ => this
  }
  def addTypeCon(name: String, con: TypeCon, pos: Pos, defId: DefId = DefId()): An[Env] =
    addTypeEntry(name, EnvTypeCon(con, defId), pos)
  // adding namespaces
  // members are added separately by entering its body (enterNamespace, leaveNamespace)
  def addStandaloneNamespace(name: String, nsId: NsId, defId: DefId, pos: Pos): An[Env] =
    addTypeEntry(name, EnvNamespace(nsId, defId, pos), pos).flatMap { envWithType =>
      val envWithValueSideNs = envWithType.addValueEntry(name, EnvNamespaceRef(nsId, defId), pos)

      // adding can fail if the name is already taken by a value, but the type side is kept
      An.deferErrors(envWithValueSideNs)(envWithType)
    }
  // a companion namespace attached to the type con of the same name in the local scope, the type and its namespace
  // become one declaration (the type's)
  def addCompanionNamespace(name: String, nsId: NsId): An[Env] = local.types.get(name) match {
    case Some(EnvTypeCon(con, defId)) =>
      val envWithCompanionType = withLocalTypes(local.types.addOrModify((name, EnvCompanion(con, nsId, defId))))

      val envWithValueSideNs = envWithCompanionType.addValueEntry(name, EnvNamespaceRef(nsId, defId), con.definedAt)

      // adding can fail if the name is already taken by a value, but the type side is kept
      An.deferErrors(envWithValueSideNs)(envWithCompanionType)
    case _ => throw new java.lang.AssertionError(safe"no type `$name` to attach a companion namespace to")
  }
  // the compiler generated `apply` of a tagged or boxed type's companion, its constructor
  // the use of the constructor is the use of the type
  def addConstructor(name: String, con: TypeCons.WrapperTypeCon, constructorType: Type): Env = local.types.get(name) match {
    case Some(EnvCompanion(_, namespace, defId)) =>
      val members = namespaceMembers(namespace)
      val constructor = EnvConstructor(con, constructorType, defId)

      members.values.add((TypeCons.ConstructorName, constructor)) match {
        case Some(values) => updateNamespaceMembers(namespace, members.copy(values = values))
        case None => throw new java.lang.AssertionError(safe"the companion of `$name` already has an `${TypeCons.ConstructorName}`")
      }
    case _ => throw new java.lang.AssertionError(safe"no companion `$name` to add a constructor to")
  }

  // the type con of a type def that owns its name in the local scope, see IndexedBlock
  def ownTypeCon(name: String, defId: DefId): Option[TypeCon] = local.types.get(name).collect {
    case EnvTypeCon(con, `defId`) => con
    case EnvCompanion(con, _, `defId`) => con
  }
  // looking up names
  def getValueEntry(name: String): Option[EnvValueEntry] = local.values.get(name).orElse(parent.values.get(name))
  def getValue(name: String): Option[EnvValue] = getValueEntry(name).collect { case value: EnvValue => value }
  def getTypeEntry(name: String): Option[EnvTypeEntry] = local.types.get(name).orElse(parent.types.get(name))
  // the companion namespace of the type declared with this name in the local scope
  def localCompanionNamespace(name: String): Option[NsId] = local.types.get(name).collect {
    case EnvCompanion(_, namespace, _) => namespace
  }
  def namespaceMembers(namespace: NsId): BlockScope = namespaces.get(namespace).getOrElse(BlockScope.empty)
  def companionTypeCon: Option[TypeCon] = inNs.flatMap(_.companionOf)

  def method(con: TypeCon, name: String): Option[EnvMethod] = methods.get(con.tcId).flatMap(_.get(name))
  def addMethod(con: TypeCon, name: String, m: EnvMethod, pos: Pos): An[Env] = {
    lazy val error =
      PosMessage(pos, safe"Method with name `${name}` already exists for type `${TypeCons.toSource(con)}`")
    val methodsUpdated = methods.get(con.tcId).getOrElse(Namespace.empty[EnvMethod]).
      add((name, m)).map(ns => methods.addOrModify((con.tcId, ns)))

    An.fromSomeOrError(methodsUpdated, error).map(m => this.copy(methods = m))
  }

  private def updateNamespaceMembers(namespace: NsId, members: BlockScope): Env =
    this.copy(namespaces = namespaces.addOrModify((namespace, members)))
  private def withLocal(nextLocal: BlockScope): Env =
    inNs.foldLeft(this.copy(local = nextLocal))((env, inNs) => env.updateNamespaceMembers(inNs.nsId, nextLocal))
  private def withLocalValues(nextValues: Namespace[EnvValueEntry]): Env = withLocal(local.copy(values = nextValues))
  private def withLocalTypes(nextTypes: Namespace[EnvTypeEntry]): Env = withLocal(local.copy(types = nextTypes))

  private def addValueEntry(name: String, entry: EnvValueEntry, pos: Pos): An[Env] =
    local.values.add((name, entry)) match {
      case Some(updatedNs) => An.valid(withLocalValues(updatedNs))
      case None => An.error(PosMessage(pos, safe"Cannot shadow existing value with same name `${name}`"))
    }
  private def addTypeEntry(name: String, entry: EnvTypeEntry, pos: Pos): An[Env] =
    local.types.add((name, entry)) match {
      case Some(updatedNs) => An.valid(withLocalTypes(updatedNs))
      case None => An.error(PosMessage(pos, safe"Cannot shadow existing type with same name `${name}`"))
    }
}

object Env {
  def empty: Env = Env(BlockScope.empty, BlockScope.empty, UniqInfo.empty, UniqInfo.empty, None, Set.empty, UniqInfo.empty)
}
