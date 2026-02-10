package io.misc4s

import io.misc4s.validation.validators.*
import io.misc4s.validation.macros.*

import scala.deriving.Mirror
import scala.compiletime.*

package object validation:

  trait ValidatorMessages:
    def message(code: String, args: Any*): String

  trait Validator[T](using ValidatorMessages):
    def validate(value: T): Result

  case class Result(messages: Map[String, Seq[String]]):
    def isValid: Boolean = messages.isEmpty

  object Validator:

    private def findAnnotations(fields: Seq[FieldInfo], fieldName: String) =
      fields
        .find(_.name == fieldName)
        .map(_.annotations)
        .getOrElse(Nil)

    extension [T](value: T)(using validator: Validator[T])
      def validate: Result = validator.validate(value)

    inline def apply[A](using validator: Validator[A]): Validator[A] = validator

    inline given derived[A](using
        m: Mirror.Of[A],
        msg: ValidatorMessages
    ): Validator[A] =

      val fields = extractMetadata[A]
      type Mets = m.MirroredElemTypes
      type Mels = m.MirroredElemLabels
      type Label = m.MirroredLabel

      inline m match
        case p: Mirror.ProductOf[A] =>
          new Validator[A]:
            override def validate(value: A): Result = {
              val results = runValidations[A, Mets, Mels](
                value.asInstanceOf[Product],
                fields
              )
              Result(results)
            }

        case _ => throw new Exception(s"can't get product of type")

    private inline def runValidations[A, Mets, Mels](
        product: Product,
        fields: Seq[FieldInfo],
        i: Int = 0,
        acc: Map[String, Seq[String]] = Map.empty
    ): Map[String, Seq[String]] =
      inline (erasedValue[Mets], erasedValue[Mels]) match
        // base case
        case _: (EmptyTuple, EmptyTuple) => acc

        case _: (met *: metsTail, mel *: melsTail) =>
          val fieldName = constValue[mel & String]
          val validations = findAnnotations(fields, fieldName)
          val newAcc =
            if validations.isEmpty
            then acc
            else
              val validator = summonInline[FieldValidator[met]]
              val value = product.productElement(i).asInstanceOf[met]
              validator.validate(fieldName, validations, value) match
                case Right(())     => acc
                case Left(results) => acc + (fieldName -> results)

          runValidations[A, metsTail, melsTail](product, fields, i + 1, newAcc)

/*
private def mkValidationUnits(
    fields: Seq[FieldInfo],
    tuple: Seq[(String, Any)]
)(using msg: ValidatorMessages): Seq[ValidatorUnit] =
  val validations =
    tuple.map { case (k, v) =>
      fields.find(_.name == k) match
        case Some(FieldInfo(_, _, annots)) =>
          val vs =
            annots.map {
              case required()                  => ???
              case str()                       => ???
              case email()                     => ???
              case regexp(pattern)             => ???
              case size(min, max)              => ???
              case option(values)              => ???
              case some()                      => ???
              case rel()                       => ???
              case choice(key, min, max, none) => ???
            }

          val groupedChoices =
            vs.filter {
              case _: VUnitChoice => true
              case _              => false
            }.map(it => it.asInstanceOf[VUnitChoice])
              .groupBy(_.key)

          val newChoices = mutable.ArrayBuffer.empty[ValidatorUnit]

          for c <- groupedChoices do
            val vsf = c._2
            val min = vsf.head.min
            val max = vsf.head.max
            val valids = vsf.map(_.run).count {
              case Right(()) => true
              case _         => false
            }

            if valids < min || valids > max
            then
              val fds = vsf.map(x => msg.message(x.fieldName))
              val left = Left(
                (
                  k,
                  msg.message(
                    "validator.choice",
                    min,
                    max,
                    fds.mkString(", ")
                  )
                )
              )
              newChoices.appendAll(
                vsf.map(_.copy(result = Some(left)))
              )
            else
              newChoices.appendAll(
                vsf.map(_.copy(result = Some(Right(()))))
              )

          vs.filter {
            case _: VUnitChoice => false
            case _              => true

          } ++ newChoices
        case _ => Nil
    }

  validations.flatten
 */
