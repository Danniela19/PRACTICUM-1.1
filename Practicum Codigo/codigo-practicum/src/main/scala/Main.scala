
package utils

import scala.util.Try

object Validaciones {

  def textoOpcional(raw: String): Option[String] =
    Option(raw).map(_.trim).filter(_.nonEmpty)


  def validarId(raw: String): Either[String, Int] =
    textoOpcional(raw)
      .toRight("El identificador es obligatorio")
      .flatMap(valor =>
        Try(valor.toInt).toEither
          .left.map(_ => "El identificador no es un entero")
      )
      .flatMap(id =>
        Either.cond(
          id > 0,
          id,
          "El identificador debe ser mayor que cero"
        )
      )

  def validarTitulo(raw: String): Either[String, String] =
    textoOpcional(raw)
      .toRight("El título es obligatorio")

  def validarPromedioVotos(raw: String): Either[String, Double] =
    textoOpcional(raw)
      .toRight("El promedio de votos es obligatorio")
      .flatMap(valor =>
        Try(valor.toDouble).toEither
          .left.map(_ => "El promedio debe ser numérico")
      )
      .flatMap(promedio =>
        Either.cond(
          promedio.isFinite && promedio >= 0.0 && promedio <= 10.0,
          promedio,
          "El promedio debe estar entre 0 y 10"
        )
      )
}

