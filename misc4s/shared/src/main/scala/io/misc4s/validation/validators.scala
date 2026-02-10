package io.misc4s.validation

object validators:

  type VNumber = Short | Int | Long | Float | Double

  extension(n: VNumber)
    infix def gt(i: VNumber): Boolean = (n, i) match
      case (x: Short, y: Short) => x > y
      case (x: Int, y: Int) => x > y
      case (x: Long, y: Long) => x > y
      case (x: Float, y: Float) => x > y
      case (x: Double, y: Double) => x > y
      case _ => false

    infix def lt(i: VNumber): Boolean = (n, i) match
      case (x: Short, y: Short) => x < y
      case (x: Int, y: Int) => x < y
      case (x: Long, y: Long) => x < y
      case (x: Float, y: Float) => x < y
      case (x: Double, y: Double) => x < y
      case _ => false

    infix def eq(i: VNumber): Boolean = (n, i) match
      case (x: Short, y: Short) => x == y
      case (x: Int, y: Int) => x == y
      case (x: Long, y: Long) => x == y
      case (x: Float, y: Float) => x == y
      case (x: Double, y: Double) => x == y
      case _ => false

  def validateNumber(fieldName: String, value: VNumber, validations: Seq[validation])
                    (using msg: ValidatorMessages): Either[Seq[String], Unit] =
    def createStringMsg(key: String, args: Any*) =
      msg.message(
        s"validation.number.min.$key",
        msg.message(fieldName) +: args *
      )

    val results =
      validations
        .foldRight(Seq.empty[String]) { (v, acc) =>
          v match
            case number(min, max) =>
              (min, max) match
                case (0, 0) => acc
                case (x, 0) if value lt x => acc :+ createStringMsg("min", min)
                case (0, x) if value gt x => acc :+ createStringMsg("max", max)
                case (x, y) if (value lt x) || (value gt y) =>
                  acc :+ createStringMsg("size", min, max)
                case _ => acc
            case required() =>
              if value eq 0 then acc :+ createStringMsg("required") else acc
            case _ => acc
        }
    if results.isEmpty
    then Left(results)
    else Right(())


  trait FieldValidator[T](using ValidatorMessages):
    def validate(
        fieldName: String,
        validations: Seq[validation],
        value: T
    ): Either[Seq[String], Unit]

  object FieldValidator:
    def apply[A](using fv: FieldValidator[A]): FieldValidator[A] = fv

  given StringValidator: (msg: ValidatorMessages) => FieldValidator[String]:
      def validate(
          fieldName: String,
          validations: Seq[validation],
          value: String
      ): Either[Seq[String], Unit] =

        def createStringMsg(key: String, args: Any*) =
          msg.message(
            s"validation.string.$key",
            msg.message(fieldName) +: args*
          )

        val results =
          validations
            .foldRight(Seq.empty[String]) { (v, acc) =>
              v match
                case string(blank, empty, min, max) =>
                  (blank, empty) match
                    case (false, _) if value.isBlank =>
                      acc :+ createStringMsg("blank")
                    case (_, false) if value.isEmpty =>
                      acc :+ createStringMsg("blank")
                    case _ =>
                      (min, max) match
                        case (0, 0) => acc
                        case (x, 0) if value.length < x =>
                          acc :+ createStringMsg("min", x)
                        case (0, x) if value.length > x =>
                          acc :+ createStringMsg("max", x)
                        case (x, y) if value.length < x || value.length > y =>
                          acc :+ createStringMsg("size", x, y)
                        case _ => acc
                case required() =>
                  value match
                    case null           => acc :+ createStringMsg("null")
                    case x if x.isEmpty => acc :+ createStringMsg("empty")
                    case _              => acc
                case _ => acc
            }
        if results.isEmpty
        then Left(results)
        else Right(())

  given ShortValidator: (msg: ValidatorMessages) => FieldValidator[Short]:
      def validate(
          fieldName: String,
          validations: Seq[validation],
          value: Short
      ): Either[Seq[String], Unit] =
        validateNumber(fieldName, value, validations)


  given IntValidator: (msg: ValidatorMessages) => FieldValidator[Int]:
      def validate(
          fieldName: String,
          validations: Seq[validation],
          value: Int
      ): Either[Seq[String], Unit] =
        validateNumber(fieldName, value, validations)

  given LongValidator: (msg: ValidatorMessages) => FieldValidator[Long]:
      def validate(
          fieldName: String,
          validations: Seq[validation],
          value: Long
      ): Either[Seq[String], Unit] =
        validateNumber(fieldName, value, validations)

  given FloatValidator: (msg: ValidatorMessages) => FieldValidator[Float]:
      def validate(
          fieldName: String,
          validations: Seq[validation],
          value: Float
      ): Either[Seq[String], Unit] =
        validateNumber(fieldName, value, validations)

  given DoubleValidator: (msg: ValidatorMessages) => FieldValidator[Double]:
      def validate(
          fieldName: String,
          validations: Seq[validation],
          value: Double
      ): Either[Seq[String], Unit] =
        validateNumber(fieldName, value, validations)

  given RelationValidator: [A <: Relation] => (msg: ValidatorMessages) =>  FieldValidator[A]:
      def validate(
        fieldName: String,
        validations: Seq[validation],
        value: A
      ): Either[Seq[String], Unit] =
        val results =
          validations
            .foldRight(Seq.empty[String]) { (v, acc) =>
              v match
                case rel() =>
                  if value == null || !value.valid
                  then acc :+ msg.message("validation.rel", msg.message(fieldName))
                  else acc
                case _ => acc
            }

        if results.isEmpty
        then Left(results)
        else Right(())

  given OptionValidator: [A: FieldValidator] => (msg: ValidatorMessages) => FieldValidator[Option[A]]:
      def validate(
        fieldName: String,
        validations: Seq[validation],
        value: Option[A]
      ): Either[Seq[String], Unit] =
        val results =
          validations
            .foldRight(Seq.empty[String]) { (v, acc) =>
              v match
                case required() =>
                  value match
                    case None | null => acc :+ msg.message("validation.required", msg.message(fieldName))
                    case Some(t) =>
                      FieldValidator[A].validate(fieldName, validations, t) match
                        case Left(seq) => acc ++ seq
                        case _ => acc
                case _ => acc
            }

        if results.isEmpty
        then Left(results)
        else Right(())

