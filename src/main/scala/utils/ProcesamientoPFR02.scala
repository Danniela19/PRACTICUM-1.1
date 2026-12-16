package utils

import scala.util.Try

case class PeliculaPrueba(id: String,title: String, voteAverage: String,
                           genres: String, ratings: String)

case class ResultadoValidacion(pelicula: PeliculaPrueba, esValida: Boolean,
                                errores: List[String],ratingsNormalizados: Option[String],
                                ratingsFueObjeto: Boolean)

object ProcesamientoPFR02 {
  // Validar el identificador de la película
  def validarId(id: String): Either[String, Int] = {
    Try(id.trim.toInt).toEither
      .left.map(_ => "El ID no es un número entero")
      .flatMap(valor =>
        Either.cond(valor > 0, valor, "El ID debe ser mayor que cero")
      )
  }

  // Validar que el título no esté vacío
  def validarTitulo(titulo: String): Either[String, String] = {
    Option(titulo).map(_.trim).filter(_.nonEmpty)
      .toRight("El título es obligatorio")
  }

  // Validar el promedio de votos
  def validarPromedioVotos(promedio: String): Either[String, Double] = {

    Try(promedio.trim.toDouble).toEither
      .left.map(_ => "El promedio no es numérico")
      .flatMap(valor => Either.cond(valor >= 0 && valor <= 10 && valor.isFinite,
          valor, "El promedio debe estar entre 0 y 10"
        )
      )
  }

  // Comprobar la estructura del arreglo de objetos
  def validarArregloObjetos(raw: String): Either[String, String] = {
    val texto = Option(raw).map(_.trim).getOrElse("")

    val estructuraCompleta = texto.startsWith("[") && texto.endsWith("]") &&
        texto.count(_ == '{') == texto.count(_ == '}')

    val clavesCorrectas = texto == "[]" || (texto.contains("id") && texto.contains("name"))

    Either.cond(estructuraCompleta && clavesCorrectas,
      texto, "El arreglo de géneros está incompleto"
    )
  }

  // Normalizar las calificaciones
  def normalizarRatings(raw: String): Either[String, String] = {
    val texto = Option(raw).map(_.trim).getOrElse("")

    val delimitadoresCorrectos = texto.count(_ == '{') == texto.count(_ == '}')

    if (texto.startsWith("[") && texto.endsWith("]") && delimitadoresCorrectos) {
      Right(texto)

    } else if (texto.startsWith("{") && texto.endsWith("}") && delimitadoresCorrectos) {
      Right(s"[$texto]")

    } else {
      Left("La estructura de ratings es inválida")
    }
  }

  // Aplicar todas las validaciones a una película
  def validarPelicula(pelicula: PeliculaPrueba): ResultadoValidacion = {
    val erroresBasicos = List(
      validarId(pelicula.id).swap.toOption,
      validarTitulo(pelicula.title).swap.toOption,
      validarPromedioVotos(pelicula.voteAverage).swap.toOption,
      validarArregloObjetos(pelicula.genres).swap.toOption
    ).flatten

    val resultadoRatings = normalizarRatings(pelicula.ratings)

    val esObjeto = pelicula.ratings.trim.startsWith("{")

    val errores = erroresBasicos ++ resultadoRatings.swap.toOption.toList

    ResultadoValidacion(
      pelicula,
      errores.isEmpty,
      errores,
      resultadoRatings.toOption,
      esObjeto
    )
  }

  // Colección de prueba
  val peliculas = Seq(

    PeliculaPrueba(
      "100",
      "Lock, Stock and Two Smoking Barrels",
      "7.5",
      """[{'id': 35, 'name': 'Comedy'}, {'id': 80, 'name': 'Crime'}]""",
      """[{"userId":92908,"rating":2.0,"timestamp":900874462}]"""
    ),

    PeliculaPrueba(
      "100089",
      "Nazis at the Center of the Earth",
      "3.2",
      """[{'id': 12, 'name': 'Adventure'}, {'id': 27, 'name': 'Horror'}""",
      """[{"userId":128177,"rating":0.5,"timestamp":1419645281}]"""
    ),

    PeliculaPrueba(
      "100183",
      "Outpost: Black Sun",
      "4.5",
      """[{'id': 28, 'name': 'Action'}, {'id': 27, 'name': 'Horror'}]""",
      """{"userId":47253,"rating":3.0,"timestamp":1377982568}"""
    )
  )

  // Ejecutar las funciones de orden superior
  def ejecutar(): Unit = {

    val resultados = peliculas.map(validarPelicula)

    val validos = resultados.filter(_.esValida)

    val invalidos = resultados.filterNot(_.esValida)

    val errores = resultados.flatMap(_.errores)

    val ratingsConvertidos = resultados.count(_.ratingsFueObjeto)

    val resumen = resultados.foldLeft((0, 0)) {
      case ((correctos, incorrectos), resultado) =>
        if (resultado.esValida)
          (correctos + 1, incorrectos)
        else
          (correctos, incorrectos + 1)
    }

    println("RESULTADOS DE LA VALIDACION")
    println("---------------------------")
    println(s"Registros analizados: ${resultados.size}")
    println(s"Registros válidos: ${validos.size}")
    println(s"Registros inválidos: ${invalidos.size}")
    println(s"Ratings convertidos: $ratingsConvertidos")

    println("\nDETALLE DE ERRORES:")

    invalidos.foreach { resultado =>
      println(s"${resultado.pelicula.title}: ${resultado.errores.mkString(", ")}"
      )
    }

    println(s"\nResumen: ${resumen._1} correctos y ${resumen._2} incorrectos")
  }
}

@main def ejecutarPFR02(): Unit = {
  ProcesamientoPFR02.ejecutar()
}
