
package utils

import java.io.*
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import java.time.LocalDate
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import scala.util.Try

case class EstructurasAnidadas(
                                coleccion: Option[String],
                                generos: String,
                                companias: String,
                                paises: String,
                                idiomas: String,
                                palabrasClave: String,
                                reparto: String,
                                equipoTecnico: String,
                                ratings: String
                              )

case class Pelicula(
                     id: Int,
                     adult: Boolean,
                     budget: Long,
                     homepage: Option[String],
                     imdbId: Option[String],
                     originalLanguage: Option[String],
                     originalTitle: Option[String],
                     overview: Option[String],
                     popularity: Option[Double],
                     posterPath: Option[String],
                     releaseDate: Option[LocalDate],
                     revenue: Long,
                     runtime: Option[Int],
                     status: Option[String],
                     tagline: Option[String],
                     title: String,
                     video: Boolean,
                     voteAverage: Double,
                     voteCount: Option[Int],
                     estructuras: EstructurasAnidadas
                   )

case class ResultadoLimpieza(pelicula: Pelicula, corregida: Boolean,
                              motivos: List[String]
                            )

object LectorLimpiezaPFR03 {
  private def leerCSV(ruta: String)(procesarFila: List[String] => Unit): Unit = {
    val lector = new BufferedReader(
      new InputStreamReader(
        Files.newInputStream(Paths.get(ruta)),
        StandardCharsets.UTF_8
      )
    )

    val campos = ListBuffer.empty[String]
    val campo = new java.lang.StringBuilder()
    var dentroComillas = false

    def cerrarCampo(): Unit = {
      campos += campo.toString
      campo.setLength(0)
    }

    def cerrarRegistro(): Unit = {
      cerrarCampo()
      if (campos.exists(_.nonEmpty)) {
        procesarFila(campos.toList)
      }
      campos.clear()
    }

    try {
      var continuar = true
      while (continuar) {
        val codigo = lector.read()
        if (codigo == -1) {
          continuar = false
          if (campos.nonEmpty || campo.length() > 0) {
            cerrarRegistro()
          }
        } else {
          val caracter = codigo.toChar
          if (caracter == '"') {
            if (dentroComillas) {
              lector.mark(1)
              val siguiente = lector.read()
              if (siguiente == '"'.toInt) {
                campo.append('"')
              } else {
                dentroComillas = false
                if (siguiente != -1) {
                  lector.reset()
                }
              }

            } else if (campo.toString.trim.isEmpty) {
              dentroComillas = true
            } else {
              campo.append(caracter)
            }
          } else if (caracter == ';' && !dentroComillas) {
            cerrarCampo()
          } else if (
            (caracter == '\n' || caracter == '\r') &&
              !dentroComillas
          ) {
            if (caracter == '\r') {
              lector.mark(1)
              val siguiente = lector.read()
              if (siguiente != '\n'.toInt && siguiente != -1) {
                lector.reset()
              }
            }
            cerrarRegistro()
          } else {
            campo.append(caracter)
          }
        }
      }
    } finally {
      lector.close()
    }
  }

  private def limpiarArreglo(
                              valor: String,
                              nombre: String,
                              claves: List[String],
                              motivos: ListBuffer[String]
                            ): String = {
    val texto = valor.trim
    if (texto.isEmpty) {
      motivos += s"$nombre: arreglo vacío normalizado"
      "[]"
    } else {
      Validaciones.validarArregloObjetos(texto, claves) match {
        case Right(correcto) =>
          correcto
        case Left(_) =>
          motivos += s"$nombre: estructura incompleta"
          "[]"
      }
    }
  }

  private def limpiarColeccion(valor: String,
                                motivos: ListBuffer[String]
                              ): Option[String] = {
    val texto = valor.trim
    if (texto.isEmpty) {
      None
    } else {
      val estructuraCorrecta =
        texto.startsWith("{") &&
          texto.endsWith("}") &&
          Validaciones.validarEstructuraAnidada(texto).isRight &&
          texto.contains("id") &&
          texto.contains("name")
      if (estructuraCorrecta) {
        Some(texto)
      } else {
        motivos += "belongs_to_collection: objeto incompleto"
        None
      }
    }
  }

  private def convertirDoubleOpcional(valor: String): Option[Double] = {
    Validaciones.limpiarTextoOpcional(valor)
      .flatMap(texto => Try(texto.toDouble).toOption)
      .filter(numero => numero.isFinite && numero >= 0)
  }

  private def convertirEnteroOpcional(valor: String): Option[Int] = {
    Validaciones.limpiarTextoOpcional(valor)
      .flatMap(texto => Try(texto.toInt).toOption)
      .filter(_ >= 0)
  }

  private def procesarRegistro(fila: List[String]): Either[String, ResultadoLimpieza] = {
    if (fila.length != 28) {
      return Left(
        s"Cantidad incorrecta de campos: ${fila.length}; se esperaban 28"
      )
    }

    val datos = fila.map(_.trim)
    val motivos = ListBuffer.empty[String]

    if (fila != datos) {
      motivos += "Espacios externos eliminados"
    }

    val datosBasicos = for {
      id <- Validaciones.validarId(datos(5))
      titulo <- Validaciones.validarTitulo(datos(20))
      adulto <- Validaciones.validarBooleano(datos(0))
      presupuesto <- Validaciones.validarImporte(datos(2))
      ingresos <- Validaciones.validarImporte(datos(15))
      promedio <- Validaciones.validarPromedioVotos(datos(22))
      video <- Validaciones.validarBooleano(datos(21))
    } yield (
      id, titulo, adulto, presupuesto,
      ingresos, promedio, video
    )

    datosBasicos.map {
      case (
        id, titulo, adulto, presupuesto,
        ingresos, promedio, video
      ) =>

        val coleccion = limpiarColeccion(datos(1), motivos)
        val generos = limpiarArreglo(datos(3), "genres", List("id", "name"), motivos)
        val companias = limpiarArreglo(datos(12), "production_companies", List("id", "name"), motivos)
        val paises = limpiarArreglo(datos(13), "production_countries", List("iso_3166_1", "name"), motivos)
        val idiomas = limpiarArreglo(datos(17), "spoken_languages", List("iso_639_1", "name"), motivos)
        val palabras = limpiarArreglo(datos(24), "keywords", List("id", "name"), motivos)
        val reparto = limpiarArreglo(datos(25), "cast", List("id", "name"), motivos)
        val equipo = limpiarArreglo(datos(26), "crew", List("id", "name"), motivos)
        val ratings =
          if (datos(27).trim.isEmpty) {
            motivos += "ratings: valor vacío normalizado"
            "[]"
          } else {
            Validaciones.normalizarRatings(datos(27)) match {
              case Right(valor) =>
                if (datos(27).trim.startsWith("{")) {
                  motivos += "ratings: objeto convertido en arreglo"
                }
                valor

              case Left(_) =>
                motivos += "ratings: estructura inválida"
                "[]"
            }
          }

        val fecha = Validaciones.validarFechaEstreno(datos(14)) match {
            case Right(valor) => valor
            case Left(_) =>
              motivos += "release_date: fecha inválida"
              None
          }

        val duracion = Validaciones.validarDuracion(datos(16)) match {
            case Right(valor) => valor
            case Left(_) =>
              motivos += "runtime: duración inválida"
              None
          }

        val popularidad = convertirDoubleOpcional(datos(10))
        if (datos(10).nonEmpty && popularidad.isEmpty) {
          motivos += "popularity: valor inválido"
        }

        val cantidadVotos = convertirEnteroOpcional(datos(23))
        if (datos(23).nonEmpty && cantidadVotos.isEmpty) {
          motivos += "vote_count: valor inválido"
        }

        val estructuras = EstructurasAnidadas(
          coleccion,
          generos,
          companias,
          paises,
          idiomas,
          palabras,
          reparto,
          equipo,
          ratings
        )

        val pelicula = Pelicula(
          id,
          adulto,
          presupuesto,
          Validaciones.limpiarTextoOpcional(datos(4)),
          Validaciones.limpiarTextoOpcional(datos(6)),
          Validaciones.limpiarTextoOpcional(datos(7)),
          Validaciones.limpiarTextoOpcional(datos(8)),
          Validaciones.limpiarTextoOpcional(datos(9)),
          popularidad,
          Validaciones.limpiarTextoOpcional(datos(11)),
          fecha,
          ingresos,
          duracion,
          Validaciones.limpiarTextoOpcional(datos(18)),
          Validaciones.limpiarTextoOpcional(datos(19)),
          titulo,
          video,
          promedio,
          cantidadVotos,
          estructuras
        )

        val salida = datos
          .updated(0, adulto.toString)
          .updated(1, coleccion.getOrElse(""))
          .updated(2, presupuesto.toString)
          .updated(3, generos)
          .updated(4, pelicula.homepage.getOrElse(""))
          .updated(5, id.toString)
          .updated(6, pelicula.imdbId.getOrElse(""))
          .updated(7, pelicula.originalLanguage.getOrElse(""))
          .updated(8, pelicula.originalTitle.getOrElse(""))
          .updated(9, pelicula.overview.getOrElse(""))
          .updated(10, popularidad.map(_.toString).getOrElse(""))
          .updated(11, pelicula.posterPath.getOrElse(""))
          .updated(12, companias)
          .updated(13, paises)
          .updated(14, fecha.map(_.toString).getOrElse(""))
          .updated(15, ingresos.toString)
          .updated(16, duracion.map(_.toString).getOrElse(""))
          .updated(17, idiomas)
          .updated(18, pelicula.status.getOrElse(""))
          .updated(19, pelicula.tagline.getOrElse(""))
          .updated(20, titulo)
          .updated(21, video.toString)
          .updated(22, promedio.toString)
          .updated(23, cantidadVotos.map(_.toString).getOrElse(""))
          .updated(24, palabras)
          .updated(25, reparto)
          .updated(26, equipo)
          .updated(27, ratings)

        val cambio = fila != salida || motivos.nonEmpty

        ResultadoLimpieza(
          pelicula,
          cambio,
          motivos.toList
        )
    }
  }

  private def serializarCSV(campos: List[String]): String = {
    campos.map(valor => "\"" + valor.replace("\"", "\"\"") + "\"").mkString(";") + "\n"
  }

  def ejecutar(): Unit = {
    println("INICIANDO PROGRAMA PFR-03")
    val ruta = Paths.get("data/pi_movies_complete.csv")
    println(s"Buscando archivo: ${ruta.toAbsolutePath}")
    if (!Files.exists(ruta)) {
      println("ERROR: No se encontró el archivo CSV")
      return
    }

    println("Archivo encontrado: Iniciando lectura:")
    val entrada = ruta.toString
    val salida = "data/pi_movies_limpio.csv"
    var registrosLeidos = 0
    var registrosDescartados = 0
    var registrosCorregidos = 0
    var registrosValidos = 0
    val motivos = mutable.Map.empty[String, Int]
    def contarMotivo(motivo: String): Unit = {
      motivos.update(
        motivo,
        motivos.getOrElse(motivo, 0) + 1
      )
    }

    val escritor = new BufferedWriter(
      new OutputStreamWriter(
        new FileOutputStream(salida),
        StandardCharsets.UTF_8
      )
    )

    var primeraFila = true
    try {
      leerCSV(entrada) { fila =>
        if (primeraFila) {
          primeraFila = false
          escritor.write(serializarCSV(fila.map(_.trim)))
        } else {
          registrosLeidos += 1
          if (registrosLeidos % 500 == 0) {
            println(s"Registros procesados: $registrosLeidos")
          }
          procesarRegistro(fila) match {
            case Right(resultado) =>
              registrosValidos += 1
              if (resultado.corregida) {
                registrosCorregidos += 1
              }

              resultado.motivos.foreach(contarMotivo)
              val p = resultado.pelicula
              val e = p.estructuras
              val filaLimpia = List(
                p.adult.toString,
                e.coleccion.getOrElse(""),
                p.budget.toString,
                e.generos,
                p.homepage.getOrElse(""),
                p.id.toString,
                p.imdbId.getOrElse(""),
                p.originalLanguage.getOrElse(""),
                p.originalTitle.getOrElse(""),
                p.overview.getOrElse(""),
                p.popularity.map(_.toString).getOrElse(""),
                p.posterPath.getOrElse(""),
                e.companias,
                e.paises,
                p.releaseDate.map(_.toString).getOrElse(""),
                p.revenue.toString,
                p.runtime.map(_.toString).getOrElse(""),
                e.idiomas,
                p.status.getOrElse(""),
                p.tagline.getOrElse(""),
                p.title,
                p.video.toString,
                p.voteAverage.toString,
                p.voteCount.map(_.toString).getOrElse(""),
                e.palabrasClave,
                e.reparto,
                e.equipoTecnico,
                e.ratings
              )

              escritor.write(serializarCSV(filaLimpia))
            case Left(error) =>
              registrosDescartados += 1
              contarMotivo(error)
          }
        }
      }

    } catch {
      case ex: Exception =>
        println(s"ERROR durante la lectura: ${ex.getMessage}")
        throw ex
    } finally {
      escritor.close()
    }
    println()
    println("RESUMEN DE LECTURA Y LIMPIEZA:")
    println(s"Registros leídos: $registrosLeidos")
    println(s"Registros descartados: $registrosDescartados")
    println(s"Registros corregidos: $registrosCorregidos")
    println(s"Registros válidos finales: $registrosValidos")
    println(s"Archivo generado: $salida")

    println()
    println("MOTIVOS DE CORRECCIÓN O DESCARTE:")
    val motivosFiltrados = motivos.toList.filter(_._2 > 0)
    val motivosTexto = motivosFiltrados.flatMap {
        case (motivo, cantidad) =>
          List(s"$motivo: $cantidad")
      }

    motivosTexto.foreach(println)
    val totalIncidencias = motivosFiltrados.map(_._2).foldLeft(0)(_ + _)
    println(s"Incidencias registradas: $totalIncidencias")
  }
}

@main def ejecutarPFR03(): Unit = {
  LectorLimpiezaPFR03.ejecutar()
}
