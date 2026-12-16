package utils
import java.time.LocalDate
import scala.util.Try

object Validaciones {

  // Validar que el ID sea un entero positivo
  def validarId(valor: String): Either[String, Int] = {
    Option(valor).map(_.trim).filter(_.nonEmpty).toRight("El ID está vacío")
      .flatMap { texto => Try(texto.toInt).toEither
          .left.map(_ => "El ID debe ser un número entero")
      }
      .flatMap { numero =>
        Either.cond(numero > 0, numero, "El ID debe ser mayor que cero"
        )
      }
  }

  // Validar que el título sea obligatorio
  def validarTitulo(valor: String): Either[String, String] = {
    Option(valor).map(_.trim).filter(_.nonEmpty)
      .toRight("El título es obligatorio")
  }

  // Limpiar textos opcionales
  def limpiarTextoOpcional(valor: String): Option[String] = {
    Option(valor).map(_.trim).filter(_.nonEmpty)
  }

  // Validar el promedio de votos entre 0 y 10
  def validarPromedioVotos(valor: String): Either[String, Double] = {
    Try(valor.trim.toDouble).toEither
      .left.map(_ => "El promedio debe ser numérico")
      .flatMap { numero => Either.cond(
          numero.isFinite && numero >= 0 && numero <= 10,
          numero, "El promedio debe estar entre 0 y 10"
        )
      }
  }

  // Validar una fecha con formato anio-mes-dia
  def validarFechaEstreno(valor: String): Either[String, Option[LocalDate]] = {
    limpiarTextoOpcional(valor) match {
      case None => Right(None)

      case Some(fecha) =>
        Try(LocalDate.parse(fecha)).toEither
          .left.map(_ => "La fecha de estreno no es válida").map(Some(_))
    }
  }

  // Validar importes como presupuesto e ingresos
  def validarImporte(valor: String): Either[String, Long] = {
    Try(valor.trim.toLong).toEither
      .left.map(_ => "El importe debe ser un número entero")
      .flatMap { numero => Either.cond(numero >= 0, numero, "El importe no puede ser negativo")
      }
  }

  // Validar la duración de una película
  def validarDuracion(valor: String): Either[String, Option[Int]] = {
    limpiarTextoOpcional(valor) match {
      case None => Right(None)
      case Some(texto) =>
        Try(texto.toInt).toEither
          .left.map(_ => "La duración debe ser un número entero")
          .flatMap { numero => Either.cond(numero >= 0,
              Some(numero), "La duración no puede ser negativa")
          }
    }
  }

  // Validar valores booleanos
  def validarBooleano(valor: String): Either[String, Boolean] = {
    Option(valor).map(_.trim.toLowerCase) match {
      case Some("true")  => Right(true)
      case Some("false") => Right(false)
      case _             => Left("El valor debe ser true o false")
    }
  }

  // Comprobar que el CSV tenga exactamente 28 campos
  def validarCantidadColumnas(campos: Seq[String]): Either[String, Seq[String]] = {
    Either.cond(campos.length == 28, campos,
      s"Se esperaban 28 campos y se encontraron ${campos.length}"
    )
  }

  // Comprobar delimitadores básicos de una estructura anidada
  def validarEstructuraAnidada(valor: String): Either[String, String] = {

    val texto = Option(valor).map(_.trim).getOrElse("")

    val llavesCorrectas = texto.count(_ == '{') == texto.count(_ == '}')

    val corchetesCorrectos = texto.count(_ == '[') == texto.count(_ == ']')

    Either.cond(texto.nonEmpty && llavesCorrectas && corchetesCorrectos,
      texto, "La estructura anidada está incompleta"
    )
  }

  // Validar arreglos de objetos, por ejemplo genres y keywords
  def validarArregloObjetos(valor: String, claves: List[String]
                           ): Either[String, String] = {

    val texto = Option(valor).map(_.trim).getOrElse("")

    val esArreglo = texto.startsWith("[") && texto.endsWith("]")

    val estructuraCorrecta = validarEstructuraAnidada(texto).isRight

    val clavesCorrectas = texto == "[]" ||
        claves.forall(clave => texto.contains(clave))

    Either.cond(esArreglo && estructuraCorrecta && clavesCorrectas,
      texto, "El arreglo de objetos está incompleto o no tiene las claves requeridas"
    )
  }

  // Convertir un objeto individual de ratings en una lista.
  def normalizarRatings(valor: String): Either[String, String] = {

    val texto = Option(valor).map(_.trim).getOrElse("")

    val estructuraCorrecta = validarEstructuraAnidada(texto).isRight

    val clavesCorrectas =
      List("userId", "rating", "timestamp").forall(clave => texto.contains(clave))

    if (!estructuraCorrecta || !clavesCorrectas) {
      Left("La estructura de ratings no es válida")

    } else if (texto.startsWith("[") && texto.endsWith("]")) {
      Right(texto)

    } else if (texto.startsWith("{") && texto.endsWith("}")) {
      Right(s"[$texto]")

    } else {
      Left("Ratings debe ser un objeto o un arreglo de objetos")
    }
  }
}