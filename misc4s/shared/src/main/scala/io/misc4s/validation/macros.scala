package io.misc4s.validation

import scala.quoted.*

object macros:

  case class FieldInfo(
      name: String,
      annotations: Seq[validation]
  )

  // Macro principal para extrair metadados
  inline def extractMetadata[T]: Seq[FieldInfo] = ${ extractMetadataImpl[T] }

  def extractMetadataImpl[T: Type](using
      Quotes
  ): Expr[Seq[FieldInfo]] = {
    import quotes.reflect.*

    val targetSym = TypeRepr.of[T].typeSymbol
    val baseAnnoType = TypeRepr.of[validation]

    def getAnnotations[A <: validation](using
        Type[A]
    ): Seq[Expr[(String, Seq[A])]] = {
      val fields = targetSym.caseFields
      // Constrói a expressão do Map
      val entries = fields.map { field =>
        val fieldName = Expr(field.name)
        // Filtra apenas anotações que estendem BaseAnnotation
        val fieldAnnotations = field.annotations.filter { anno =>
          anno.tpe <:< baseAnnoType
        }
        // Converte as anotações encontradas para uma expressão de lista
        val annotationExprs = fieldAnnotations.map { anno =>
          // Para cada anotação, criamos uma expressão para instanciá-la
          val annoTerm = anno.asExpr.asInstanceOf[Expr[A]]
          annoTerm
        }
        val annoListExpr = Expr.ofSeq(annotationExprs)
        // Cria a entrada do map (nome do campo -> lista de anotações)
        '{ ($fieldName, $annoListExpr) }
      }
      entries.toSeq
    }

    val values = getAnnotations[validation].map: expr =>
      '{ FieldInfo($expr._1, $expr._2) }

    Expr.ofSeq(values)
  }
