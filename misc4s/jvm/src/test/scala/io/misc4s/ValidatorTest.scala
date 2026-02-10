package io.misc4s

import io.misc4s.validation.*
import io.misc4s.validation.Validator.validate
import org.scalatest.funsuite.AnyFunSuite

val messages = Map(
  "validator.required" -> "value required for field %s",
  "validator.some" -> "value required for field %s",
  "validator.email" -> "invalid e-mail for field %s",
  "validator.regexp" -> "invalid pattern for field %s",
  "validator.size" -> "size for field %s must be %s and %s",
  "validator.option" -> "value for field %s must be one of %s",
  "validator.rel" -> "value for field %s is required",
  "validator.choice" -> "select %s option(s) of %d between fields %s",
)

given ValidatorMessages:
  override def message(code: String, args: Any*): String = messages.getOrElse(code, code)

case class ValueRelation(id: Int) extends Relation:
  override def valid: Boolean = id > 0


case class Value(
                  id: Int = 0,
                  @required name: String = "",
                  @email email: String = "",
                  @regexp(pattern = "\\+d") regexp: String = "",
                  @required @rel rel: Option[ValueRelation] = None,
                  @choice(group = "c") rel1: Option[ValueRelation] = None,
                  @choice(group = "c") rel2: Option[ValueRelation] = None
                ) derives Validator

// sbt testOnly *RouterTest
class ValidatorTest extends AnyFunSuite:

  test("test validator") {

    val value = Value()
    val result = value.validate
    assert(result.messages.size == 7)
  }




