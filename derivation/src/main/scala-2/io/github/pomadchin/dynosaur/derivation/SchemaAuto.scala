package io.github.pomadchin.dynosaur.derivation

import dynosaur.Schema

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

object SchemaAuto {
  def derive[T]: Schema[T] = macro SchemaMacro.implNoDiscriminator[T]

  def derive[T](nullabilityLenient: Boolean): Schema[T] =
    macro SchemaMacro.implNoDiscriminatorAndNullability[T]

  def derive[T](discriminatorName: String): Schema[T] =
    macro SchemaMacro.implWithDiscriminator[T]

  def derive[T](discriminatorName: String, nullabilityLenient: Boolean): Schema[T] =
    macro SchemaMacro.implWithDiscriminatorAndNullability[T]

  def derive[T](discriminatorName: Option[String], nullabilityLenient: Boolean): Schema[T] =
    macro SchemaMacro.implWithOptionalDiscriminatorAndNullability[T]
}

object SchemaMacro {
  def implNoDiscriminator[T: c.WeakTypeTag](c: blackbox.Context): c.Expr[Schema[T]] =
    impl(c)(None, nullabilityLenient = true)

  def implNoDiscriminatorAndNullability[T: c.WeakTypeTag](c: blackbox.Context)(nullabilityLenient: c.Expr[Boolean]): c.Expr[Schema[T]] = {
    impl(c)(None, literalBoolean(c)(nullabilityLenient, "nullabilityLenient"))
  }

  def implWithDiscriminator[T: c.WeakTypeTag](c: blackbox.Context)(discriminatorName: c.Expr[String]): c.Expr[Schema[T]] = {
    impl(c)(Some(literalString(c)(discriminatorName, "discriminatorName")), nullabilityLenient = true)
  }

  def implWithDiscriminatorAndNullability[T: c.WeakTypeTag](
    c: blackbox.Context
  )(discriminatorName: c.Expr[String], nullabilityLenient: c.Expr[Boolean]): c.Expr[Schema[T]] = {
    val discriminator = literalString(c)(discriminatorName, "discriminatorName")
    val nullability = literalBoolean(c)(nullabilityLenient, "nullabilityLenient")
    impl(c)(Some(discriminator), nullability)
  }

  def implWithOptionalDiscriminatorAndNullability[T: c.WeakTypeTag](
    c: blackbox.Context
  )(discriminatorName: c.Expr[Option[String]], nullabilityLenient: c.Expr[Boolean]): c.Expr[Schema[T]] = {
    import c.universe._

    val discriminator =
      try c.eval[Option[String]](c.Expr[Option[String]](c.untypecheck(discriminatorName.tree.duplicate)))
      catch {
        case _: Throwable =>
          c.abort(c.enclosingPosition, s"discriminatorName must be a compile-time Option[String], got ${showCode(discriminatorName.tree)}")
      }
    val nullability = literalBoolean(c)(nullabilityLenient, "nullabilityLenient")

    impl(c)(discriminator, nullability)
  }

  // macro arguments are read at compile time, so they must be literals
  private def literalBoolean(c: blackbox.Context)(e: c.Expr[Boolean], param: String): Boolean = {
    import c.universe._
    e.tree match {
      case Literal(Constant(value: Boolean)) => value
      case other => c.abort(other.pos, s"$param must be a literal true or false, got: ${showCode(other)}")
    }
  }

  private def literalString(c: blackbox.Context)(e: c.Expr[String], param: String): String = {
    import c.universe._
    e.tree match {
      case Literal(Constant(value: String)) => value
      case other => c.abort(other.pos, s"$param must be a literal string, got: ${showCode(other)}")
    }
  }

  private def impl[T: c.WeakTypeTag](c: blackbox.Context)(discriminatorName: Option[String], nullabilityLenient: Boolean): c.Expr[Schema[T]] = {
    import c.universe._
    val sym = weakTypeOf[T].typeSymbol.asClass

    if (sym.isSealed) sumImpl[T](c)(discriminatorName, nullabilityLenient)
    else productImpl[T](c)(discriminatorName, nullabilityLenient)
  }

  // when nullabilityLenient is set to true, optional fields can be interpreted as either explicitly null or as completely missing
  // schema favours missing fields on writes, but accepts both on reads
  private def productImpl[T: c.WeakTypeTag](c: blackbox.Context)(discriminatorName: Option[String], nullabilityLenient: Boolean): c.Expr[Schema[T]] = {
    import c.universe._

    val tpe = weakTypeOf[T]
    val companion = tpe.typeSymbol.companion
    val fields = tpe.decls.collect {
      case m: MethodSymbol if m.isCaseAccessor => m
    }.toList

    // Generate:
    // (field("name", _.name), field.opt("opt", _.opt), ...).mapN(Companion.apply)
    // however this approach is limited by the function arity of 22
    // the solution is to recursively split fields into tuples of 22
    // ((field1, field2, ... (field21, field22, ...))
    val fieldTrees = fields.map { field =>
      // scalafix:off Disable.toString
      val name = field.name.decodedName.toString
      // scalafix:on
      val getter = q"(x: $tpe) => x.${field.name}"
      val getterNullable = q"(x: $tpe) => x.${field.name}.map(_root_.scala.Some(_))"

      // resolve the field type as seen from the concrete type, so type parameters are substituted:
      // for F[Int] the field `value: A` becomes Int; for (Int, String) `_1: T1` becomes Int
      // val fieldType = field.returnType is not enough
      val fieldType = field.typeSignatureIn(tpe).finalResultType

      // None.type is never written; on reads it is always None, any stored value is ignored
      if (fieldType =:= typeOf[None.type])
        q"""field.opt[_root_.dynosaur.DynamoValue]($name, (_: $tpe) => _root_.scala.None).map(_ => _root_.scala.None)"""
      // Some[A] is a required field of type A, wrapped into Some on reads
      else if (fieldType.typeSymbol == typeOf[Some[?]].typeSymbol)
        q"""field[${fieldType.typeArgs.head}]($name, (x: $tpe) => x.${field.name}.value).map(_root_.scala.Some(_))"""
      // Option[A] is an optional field of type A
      else if (fieldType.typeConstructor <:< typeOf[Option[?]].typeConstructor)
        fieldType match {
          case TypeRef(_, _, List(inner)) =>
            if (nullabilityLenient)
              q"""field.opt[$fieldType]($name, $getterNullable)(_root_.dynosaur.Schema.nullable).map(_.flatten)"""
            else
              q"""field.opt[$inner]($name, $getter)"""
          case _ =>
            c.abort(
              c.enclosingPosition,
              s"Expected Option[?], but got: $fieldType"
            )
        }
      else q"""field[$fieldType]($name, $getter)"""
    }

    // index names, to pass into the case class constructor to overcome arity limitation
    val paramNames = fields.indices.map(i => TermName(s"x$i")).toList

    def groupTupled(list: List[Tree]): Tree =
      if (list.length <= 22) q"(..$list)"
      else {
        val (head, tail) = list.splitAt(21)
        q"(..$head, ${groupTupled(tail)}.tupled)"
      }

    def groupPattern(list: List[TermName]): Tree =
      if (list.length <= 22) pq"(..${list.map(p => pq"$p")})"
      else {
        val (head, tail) = list.splitAt(21)
        pq"(..${head.map(p => pq"$p")}, ${groupPattern(tail)})"
      }

    val nestedTuple = groupTupled(fieldTrees)
    val nestedPattern = groupPattern(paramNames)
    val constructorCall = q"$companion(..$paramNames)"
    val convertedRecord =
      if (paramNames.length == 1)
        q"$nestedTuple.map { case $nestedPattern => $constructorCall }"
      else
        q"$nestedTuple.mapN { case $nestedPattern => $constructorCall }"

    // scalafix:off Disable.toString
    val companionLiteral = Literal(Constant(companion.name.toString))
    // scalafix:on
    val discriminatorLiteral = discriminatorName.map(str => Literal(Constant(str)))

    // const is used a discriminator
    val discriminatedRecord =
      discriminatorLiteral.fold(convertedRecord)(discriminator => q"""field.const[_root_.scala.Predef.String]($discriminator, $companionLiteral) *> $convertedRecord""")

    val instance =
      q"""
        import _root_.cats.syntax.apply._
        _root_.dynosaur.Schema.record[$tpe] { field => $discriminatedRecord }
      """

    c.Expr[Schema[T]](instance)
  }

  private def sumImpl[T: c.WeakTypeTag](c: blackbox.Context)(discriminatorName: Option[String], nullabilityLenient: Boolean): c.Expr[Schema[T]] = {
    import c.universe._

    val tpe = weakTypeOf[T]
    val sym = tpe.typeSymbol.asClass

    // collect all direct subclasses
    val knownDirectSubclasses = sym.knownDirectSubclasses.toList
    if (knownDirectSubclasses.isEmpty)
      c.abort(c.enclosingPosition, s"Sealed type ${sym.fullName} has no known direct subclasses (macro visibility issue).")

    // map Base[A, B, ...] type args onto subclass if needed
    def applyTypeArgs(sub: Symbol): Type = {
      val raw = sub.asType.toType
      if (tpe.typeArgs.nonEmpty && raw.typeParams.nonEmpty && raw.typeParams.size == tpe.typeArgs.size)
        appliedType(raw.typeConstructor, tpe.typeArgs)
      else raw
    }

    // declaration order, to align with the Scala 3 Mirror;
    // symbols loaded from a compiled jar have no position; fall back to the name order there
    val orderedSubclasses =
      if (knownDirectSubclasses.forall(_.pos != NoPosition)) knownDirectSubclasses.sortBy(_.pos.point)
      else knownDirectSubclasses.sortBy(_.fullName)

    val knownDirectSubclassesTypes = orderedSubclasses.map(applyTypeArgs)

    // for each subtype S, expand:
    //   val sS = SchemaAuto.derive[S](discriminatorName, nullabilityLenient)
    //   val aS = alt[S](sS)(implicitly[Prism[T, S]])
    // then combine with |+|
    val altTrees = knownDirectSubclassesTypes.map { tpe =>
      val schemaTpe = appliedType(typeOf[Schema[?]].typeConstructor, List(tpe))
      c.inferImplicitValue(schemaTpe, silent = true) match {
        case EmptyTree => q"""alt(_root_.io.github.pomadchin.dynosaur.derivation.SchemaAuto.derive[$tpe]($discriminatorName, $nullabilityLenient))"""
        case schema => q"""alt($schema)"""
      }
    }
    val combined = altTrees.reduceLeft { (acc, next) => q"$acc |+| $next" }

    val tree =
      q"""
        import _root_.cats.syntax.semigroup._
        _root_.dynosaur.Schema.oneOf[$tpe] { alt => $combined }
      """

    c.Expr[Schema[T]](tree)
  }
}
