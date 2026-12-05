package io.github.pomadchin.dynosaur.derivation

import dynosaur.{DynamoValue, Prism, Schema}
import dynosaur.Schema.structure.{Alt, Field}
import dynosaur.Schema.AltBuilder

import cats.syntax.apply.*
import cats.syntax.option.*
import cats.syntax.semigroup.*
import cats.free.FreeApplicative
import cats.data.Chain

import scala.deriving.Mirror
import scala.compiletime.{constValue, constValueTuple, erasedValue, requireConst, summonFrom, summonInline}

object SchemaAuto:
  inline def derive[T](using m: Mirror.Of[T]): Schema[T] = derive[T](true)

  inline def derive[T](inline nullabilityLenient: Boolean)(using m: Mirror.Of[T]): Schema[T] =
    derive[T](None, nullabilityLenient)

  inline def derive[T](inline discriminatorName: String)(using m: Mirror.Of[T]): Schema[T] =
    derive[T](discriminatorName, true)

  inline def derive[T](inline discriminatorName: String, inline nullabilityLenient: Boolean)(using m: Mirror.Of[T]): Schema[T] =
    derive[T](Some(discriminatorName), nullabilityLenient)

  // arguments must be compile-time constants, same as the Scala 2 macro
  inline def derive[T](inline discriminatorName: Option[String], inline nullabilityLenient: Boolean)(using m: Mirror.Of[T]): Schema[T] =
    requireConst(nullabilityLenient)
    requireConstOption(discriminatorName)
    inline m match
      case p: Mirror.ProductOf[T] => deriveProduct[T](discriminatorName, nullabilityLenient)(using p)
      case s: Mirror.SumOf[T] => deriveSum[T](discriminatorName, nullabilityLenient)(using s)

  // when nullabilityLenient is set to true, optional fields can be interpreted as either explicitly null or as completely missing
  // schema favours missing fields on writes, but accepts both on reads
  private inline def deriveProduct[T](inline discriminatorName: Option[String], inline nullabilityLenient: Boolean)(using m: Mirror.ProductOf[T]): Schema[T] =
    val names = constValueTuple[m.MirroredElemLabels].toList.map(_.toString)
    // field values are accumulated as a flat List[Any] in declaration order
    val fields = collectFields[T, m.MirroredElemTypes](names, 0)(using nullabilityLenient).map(values => m.fromProduct(Tuple.fromArray(values.toArray)))

    // discriminatorName is a compile-time constant, so only the matching branch is generated
    inline discriminatorName match
      case Some(discriminator) =>
        val className = constValue[m.MirroredLabel]
        Schema.fields(Schema.field[T].const[String](discriminator, className) *> fields)
      case None =>
        Schema.fields(fields)

  // fields are processed in chunks of 21 to stay within the inline recursion limit (-Xmax-inlines, 32 by default)
  private inline def collectFields[T, Elems <: Tuple](names: List[String], idx: Int)(using inline nullabilityLenient: Boolean): FreeApplicative[Field[T, *], List[Any]] =
    inline erasedValue[Elems] match
      case _: EmptyTuple =>
        FreeApplicative.pure(Nil)
      case _: (t0 *: t1 *: t2 *: t3 *: t4 *: t5 *: t6 *: t7 *: t8 *: t9 *: t10 *: t11 *: t12 *: t13 *: t14 *: t15 *: t16 *: t17 *: t18 *: t19 *: t20 *: tail) =>
        val (headNames, tailNames) = names.splitAt(21)
        val head = buildField[T, Tuple.Take[Elems, 21]](headNames, idx)
        val tail = collectFields[T, Tuple.Drop[Elems, 21]](tailNames, idx + 21)
        (head, tail).mapN(_ ::: _)
      case _ =>
        buildField[T, Elems](names, idx)

  private inline def buildField[T, Elems <: Tuple](names: List[String], idx: Int)(using inline nullabilityLenient: Boolean): FreeApplicative[Field[T, *], List[Any]] =
    inline erasedValue[Elems] match
      case _: EmptyTuple =>
        FreeApplicative.pure(Nil)
      case _: (h *: t) =>
        val head = fieldFor[T, h](names.head, idx)
        val tail = buildField[T, t](names.tail, idx + 1)
        (head, tail).mapN(_ :: _)

  private inline def fieldFor[T, A](name: String, idx: Int)(using inline nullabilityLenient: Boolean): FreeApplicative[Field[T, *], A] =
    inline erasedValue[A] match
      // None.type is never written; on reads it is always None, any stored value is ignored
      case _: None.type =>
        val field = Schema.field[T].opt[DynamoValue](name, (_: T) => None).map(_ => None)
        summonInline[None.type =:= A].liftCo(field)

      // Some[a] is a required field of type a, wrapped into Some on reads
      case _: Some[a] =>
        val schema = summonInline[Schema[a]]
        val getter: T => a = (t: T) => t.productElement[Some[a]](idx).value
        val field = Schema.field[T](name, getter)(using schema).map(Some(_))
        summonInline[Some[a] =:= A].liftCo(field)

      // Option[A] is an optional field of type A
      case _: Option[a] =>
        val schema = summonInline[Schema[a]]
        val getter: T => Option[a] = (t: T) => t.productElement[Option[a]](idx)

        // nullabilityLenient should be a compile-time constant
        val field =
          inline if nullabilityLenient then Schema.field[T].opt[Option[a]](name, getter(_).map(_.some))(using Schema.nullable[a](using schema)).map(_.flatten)
          else Schema.field[T].opt[a](name, getter)(using schema)

        // FreeApplicative[Field[T, *], Option[a]] =:= FreeApplicative[Field[T, *], A]
        summonInline[Option[a] =:= A].liftCo(field)

      case _ =>
        val schema = summonInline[Schema[A]]
        val getter: T => A = (t: T) => t.productElement[A](idx)
        Schema.field[T](name, getter)(using schema)

  private inline def deriveSum[T](inline discriminatorName: Option[String], inline nullabilityLenient: Boolean)(using m: Mirror.SumOf[T]): Schema[T] =
    Schema.oneOf[T](altBuilder[T, m.MirroredElemTypes](_, discriminatorName, nullabilityLenient))

  private inline def altBuilder[T, Elems <: Tuple](alt: AltBuilder[T], inline discriminatorName: Option[String], inline nullabilityLenient: Boolean): Chain[Alt[T]] =
    inline erasedValue[Elems] match
      case _: EmptyTuple =>
        Chain.nil
      case _: (h *: t) =>
        // attempt to summon Schema[h], if not found, derive it
        val headSchema = summonOrElse(derive[h](discriminatorName, nullabilityLenient)(using summonInline[Mirror.Of[h]]))
        val head = alt[h](headSchema)(using summonInline[Prism[T, h]])

        inline erasedValue[t] match
          case _: EmptyTuple => head
          case _ => head |+| altBuilder[T, t](alt, discriminatorName, nullabilityLenient)

  private inline def requireConstOption(inline value: Option[String]): Unit =
    inline value match
      case Some(name) => requireConst(name)
      case None => ()

  private inline def summonOrElse[T](orElse: => T): T = summonFrom {
    case t: T => t
    case _ => orElse
  }

  extension [T](t: T)
    inline def productElement[R](idx: Int): R =
      summonInline[T <:< Product](t).productElement(idx).asInstanceOf[R]
