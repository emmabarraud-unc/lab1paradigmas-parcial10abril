// import org.json4s._
// import org.json4s.jackson.JsonMethods._
// import scala.io.Source

// object Main {
//   // Define `Subscription` as a simple tuple type alias
//   type Subscription = (String, String)

//     // Pure function to read subscriptions from a JSON file
//   def readSubscriptions(path: String): List[Subscription] = {
//     val source = Source.fromFile(path)
//     val jsonString = source.mkString
//     implicit val formats: Formats = DefaultFormats

//     val json = parse(jsonString)
//     val subscriptions = json.extract[List[Map[String, String]]].map { subscriptionMap =>
//       (subscriptionMap("name"), subscriptionMap("url"))
//     }
//     subscriptions
//   }

//   def readPosts(url: String): List[String] = {
//     val source = Source.fromURL(url)
//     val jsonContent = source.mkString
//     implicit val formats: Formats = DefaultFormats

//     val json = parse(jsonContent)
//     val children = (json \ "data" \ "children").extract[List[JValue]]

//     children.map { child =>
//       val data = child \ "data"
//       val title = (data \ "title").extract[String]
//       title
//     }
//   }

//   // FUNCIONES AUXILIARES PARA IMPRIMIR UN POST Y UN SUBSCRIPTION
//   // PUEDEN SER MODIFICADAS PARA AGREGAR OPTION Y COMPLETAR EL EJERCICIO 3
//   // def printPost(post: Post): Unit = {
//   //   val content = post._2
//   //   val truncatedContent = if (content.length > 80) content.take(80) else content
//   //   println(s"${post._1} by **${post._3}**")
//   //   println(truncatedContent)
//   //   println("-----------------------")
//   // }

//   // def printSubscription(allPosts: (String, List[Post])): Unit = {
//   //   val url = posts._1
//   //   println(s"Posts from: $url")
//   //   posts._2.map(printPost)
//   // }

//   // Main function to run
//   def main(args: Array[String]): Unit = {
//     val header = s"Reddit Post Parser\n${"=" * 40}"

//     println("=======================")
//     println("EJ1: LEER SUSCRIPCIONES")
//     val subscriptions: List[Subscription] = readSubscriptions("subscriptions.json")

//     // Print subscriptions read - We can use imperative for I/O
//     for (subscription <- subscriptions) {
//       println(subscription)
//     }

//     println("=======================")
//     println("")
//     println("=======================")
//     println("EJ2: DESCARGAR POSTS")

//     // Descargar y parsear los posts
//     var allPosts: List[String] = List.empty
//     for (subscription <- subscriptions) {
//       var postTitles = readPosts(subscription._2)
//       allPosts = allPosts ++ postTitles
//     }

//     println("=======================")
//     println("")
//     println("=======================")
//     println("EJ3: IMPRIMIR POSTS Y CONTEO DE PALABRAS CENSURADAS")

//     // Print final results
//     //allPosts.map(printSubscription)
//     println("=======================")
//   }
// }

import org.json4s._
import org.json4s.jackson.JsonMethods._
import scala.io.Source

object Main {

  // CAMBIO EJ1: agregamos Option[Int] y Option[String] para count y before
  // porque esos campos pueden o no estar en el JSON
  // Antes: type Subscription = (String, String)
  type Subscription = (String, String, Option[Int], Option[String])

  // CAMBIO EJ3: agregamos subreddit al Post para poder agrupar por suscripcion
  // sin tener que descargar los posts dos veces
  // Antes: type Post = (String, String, String)  → (title, selftext, author)
  // Ahora: (subreddit, title, selftext, author)
  type Post = (String, String, String, String)

  // palabras censuradas para el ejercicio 3
  // Set en lugar de List porque Set.contains es O(1) — mas eficiente para buscar
  val bannedWords: Set[String] = Set(
    "llm",
    "llms",
    "ai",
    "chatgpt",
    "copilot",
    "claude",
    "ml",
    "gemini",
    "agent",
    "agentic"
  )

  // CAMBIO EJ1: ahora lee los 4 campos del JSON
  // CAMBIO EJ1: try/finally interno para evitar resource leak
  // CAMBIO EJ1: try/catch externo para manejar error de archivo no encontrado → None
  // CAMBIO EJ1: manejo de campos faltantes con flatMap + try/catch → funcion pura
  // Antes: devolvía List[Subscription] sin manejo de errores, sin cerrar source
  // Ahora: devuelve Option[List[Subscription]] — None si el archivo no existe
  def readSubscriptions(path: String): Option[List[Subscription]] = {
    // try/catch externo: atrapa errores de archivo no encontrado, JSON invalido, etc.
    try {
      val source = Source.fromFile(path)
      // try/finally interno: garantiza que el source se cierra aunque explote algo
      try {
        val jsonString                = source.mkString
        implicit val formats: Formats = DefaultFormats
        val json                      = parse(jsonString)

        // CAMBIO EJ1: Map[String, JValue] en lugar de Map[String, String]
        // porque count es un numero — JValue puede ser JString, JInt, etc.
        // CAMBIO EJ1: flatMap en lugar de map para descartar suscripciones invalidas
        // map devolveria List[Option[Subscription]], flatMap devuelve List[Subscription]
        val subs = json.extract[List[Map[String, JValue]]].flatMap { m =>
          // cada m es un mapa para UNA suscripcion del JSON, por ejemplo:
          // { "name" → JString("Scala"), "url" → JString("https://..."),
          //   "count" → JInt(10), "before" → JString("1sf58v3") }

          // PASO 1: buscar "name" en el mapa
          // m.get("name") devuelve Option[JValue] — Some si existe, None si no
          // flatMap abre ese Option y nos da el JValue adentro
          // extract[String] intenta convertirlo — si falla, catch devuelve None
          // resultado: Option[String]
          m.get("name")
            .flatMap { jvalue =>
              try { Some(jvalue.extract[String]) }
              catch { case _: Throwable => None }
            }
            // PASO 2: si name existe, buscamos url con la misma logica
            // si name era None, flatMap cortocircuita y devuelve None sin ejecutar esto
            // si name era Some("Scala"), abre el Some y nos da "Scala" como name
            .flatMap { name =>
              m.get("url")
                .flatMap { jvalue =>
                  try { Some(jvalue.extract[String]) }
                  catch { case _: Throwable => None }
                }
                // PASO 3: si url tambien existe, construimos la tupla
                // usamos .map (no .flatMap) porque ya tenemos name y url seguros
                .map { url =>
                  (
                    name,
                    url,
                    // count y before son opcionales — su ausencia NO descarta la suscripcion
                    // por eso van dentro del .map y no en la cadena de flatMap
                    // si no existen → None, si existen → Some(valor)
                    m.get("count").flatMap { jvalue =>
                      try { Some(jvalue.extract[Int]) }
                      catch { case _: Throwable => None }
                    },
                    m.get("before").flatMap { jvalue =>
                      try { Some(jvalue.extract[String]) }
                      catch { case _: Throwable => None }
                    }
                  )
                }
            }
        }
        // envolvemos la lista en Some porque todo salio bien
        Some(subs)
      } finally {
        // se ejecuta SIEMPRE, haya error o no — evita resource leak
        source.close()
      }
    } catch {
      // si el archivo no existe o el JSON es invalido → None
      case _: Throwable => None
    }
  }

  // CAMBIO EJ1: construye la URL con count y before si existen
  // Antes: se usaba subscription._2 directamente sin parametros
  // Ejemplo: https://www.reddit.com/r/scala/.json?count=10&before=1sf58v3
  def buildUrl(sub: Subscription): String = {
    val (_, url, count, before) = sub
    // convertimos cada Option a String de parametro, o "" si es None
    val countParam  = count.map(c => s"count=$c").getOrElse("")
    val beforeParam = before.map(b => s"before=$b").getOrElse("")
    // filtramos los vacios y unimos con & para formar el query string
    val params = List(countParam, beforeParam).filter(_.nonEmpty).mkString("&")
    if (params.nonEmpty) s"$url?$params" else url
  }

  // CAMBIO EJ2: devuelve Option[List[Post]] en lugar de List[String]
  //   Option → porque la URL puede fallar (403, no existe, red caida)
  //   List[Post] → porque ahora guardamos mas que solo el titulo
  // CAMBIO EJ2: try/catch externo atrapa errores de red (403, url invalida, etc.)
  // CAMBIO EJ2: try/finally interno cierra el source siempre
  // CAMBIO EJ3: recibe subreddit para guardarlo en cada Post
  //   asi despues podemos agrupar los posts por subreddit sin descargar de nuevo
  // Antes: readPosts(url: String): List[String] sin manejo de errores, sin cerrar source
  def readPosts(subreddit: String, url: String): Option[List[Post]] = {
    // try/catch externo: atrapa 403, url invalida, red caida, etc.
    try {
      // abrimos la conexion manualmente para agregar User-Agent
      // Reddit bloquea con 403 si no se identifica el cliente como navegador
      val source = Source.fromURL(url)
      // try/finally interno: garantiza que el source se cierra siempre
      try {
        val jsonContent               = source.mkString
        implicit val formats: Formats = DefaultFormats
        val json                      = parse(jsonContent)
        val children = (json \ "data" \ "children").extract[List[JValue]]

        // CAMBIO EJ3: extraemos title, selftext y author (no solo title)
        // extractOrElse en lugar de extract para no explotar si falta un campo
        val posts = children.map { child =>
          val data     = child \ "data"
          val title    = (data \ "title").extractOrElse[String]("")
          val selftext = (data \ "selftext").extractOrElse[String]("")
          val author   = (data \ "author").extractOrElse[String]("unknown")
          // CAMBIO EJ3: guardamos el subreddit como primer campo del Post
          (subreddit, title, selftext, author)
        }
        // envolvemos en Some porque todo salio bien
        Some(posts)
      } finally {
        source.close()
      }
    } catch {
      // si falla la red, la URL es invalida, o devuelve 403 → None
      // el programa no explota, simplemente no hay posts para esta suscripcion
      case e: Throwable =>
        println(s"Error descargando $url: ${e.getMessage}")
        None
    }
  }

  // CAMBIO EJ3: cuenta palabras censuradas en titulo y selftext del post
  def countBannedWords(post: Post): Int = {
    // ignoramos subreddit y author con _ — solo nos importa el texto
    val (_, title, selftext, _) = post
    // juntamos titulo y cuerpo, pasamos a minusculas para ignorar mayusculas
    // split("\\W+") separa por cualquier caracter que no sea letra o numero
    (title + " " + selftext).toLowerCase
      .split("\\W+")
      .count(word => bannedWords.contains(word))
  }

  // CAMBIO EJ3: imprime un post con formato
  // Antes: estaba comentado, solo tenia title y content sin autor ni palabras censuradas
  def printPost(post: Post): Unit = {
    // ignoramos subreddit — ya fue impreso por printSubscription
    val (_, title, selftext, author) = post
    // truncamos el selftext a 80 caracteres para no llenar la pantalla
    val truncated = if (selftext.length > 80) selftext.take(80) else selftext
    val banned    = countBannedWords(post)
    println(s"    $title by **$author**")
    println(s"    Contenido: $truncated")
    println(s"    Palabras censuradas: $banned")
    println("    -----------------------")
  }

  // CAMBIO EJ3: imprime todos los posts de una suscripcion
  // Antes: estaba comentado
  def printSubscription(subsWithPosts: (String, List[Post])): Unit = {
    val (url, posts) = subsWithPosts
    if (posts.nonEmpty) { //solo imprime los posteos que no esten vacios
      println(s"Posts from: $url")
      posts.foreach(printPost)
    }
    // foreach en lugar de map porque solo nos importa el efecto (imprimir)
    // map devolveria List[Unit] que no usariamos para nada
    posts.foreach(printPost)
  }

  def main(args: Array[String]): Unit = {
    println("=======================")
    println("EJ1: LEER SUSCRIPCIONES")

    // CAMBIO EJ1: readSubscriptions ahora devuelve Option[List[Subscription]]
    // match para manejar los dos casos:
    //   Some(subs) → archivo leido correctamente, usamos la lista
    //   None       → archivo no encontrado o JSON invalido, lista vacia
    val subscriptions: List[Subscription] = readSubscriptions(
      "subscriptions.json"
    ) match {
      case Some(subs) => subs
      case None       =>
        println("Error: Could not load subscriptions.")
        List.empty
    }

    // CAMBIO EJ1: imprimimos la URL construida, no la tupla cruda
    // si count o before son None → la suscripcion no tiene todos los campos
    // → imprimimos error en su lugar
    // Antes: println(subscription) → imprimia (name, url, Some(10), Some("abc"))
    for (subscription <- subscriptions) {
      // ._3 es count, ._4 es before
      // si alguno es None → campos faltantes → error
      if (subscription._3.isEmpty || subscription._4.isEmpty) {
        println("Error: Could not load subscriptions.")
      } else {
        // buildUrl construye la URL con count y before
        println(buildUrl(subscription))
      }
    }

    println("=======================")
    println("")
    println("=======================")
    println("EJ2: DESCARGAR POSTS")

    // CAMBIO EJ2: reemplazamos el for imperativo con var por flatMap (funcional)
    // Antes:
    //   var allPosts: List[String] = List.empty
    //   for (subscription <- subscriptions) {
    //     var postTitles = readPosts(subscription._2)
    //     allPosts = allPosts ++ postTitles
    //   }
    // Ahora:
    //   val → inmutable, no hay estado mutable
    //   flatMap → cada suscripcion aporta una List[Post]
    //             flatMap las aplana todas en una sola List[Post]
    //   getOrElse(List.empty) → si readPosts devuelve None, aportamos 0 posts
    val allPosts: List[Post] = subscriptions.flatMap { subscription =>
      // subscription._1 es el nombre del subreddit
      // buildUrl construye la URL con count y before si existen
      readPosts(subscription._1, buildUrl(subscription)).getOrElse(List.empty)
    }

    println(s"Total posts descargados: ${allPosts.size}")
    println("=======================")
    println("")
    println("=======================")
    println("EJ3: IMPRIMIR POSTS Y CONTEO DE PALABRAS CENSURADAS")

    // CAMBIO EJ3: agrupamos allPosts por subreddit (._1 del Post)
    // groupBy crea un Map[String, List[Post]] — clave: subreddit, valor: sus posts
    // NO descargamos de nuevo — usamos lo que ya tenemos en allPosts
    val postsBySubreddit: Map[String, List[Post]] = allPosts.groupBy(_._1)

    // para cada suscripcion, buscamos sus posts en el mapa y los imprimimos
    // getOrElse(List.empty) por si el subreddit no tenia posts (fallo la descarga)
    subscriptions.foreach { subscription =>
      val name  = subscription._1
      val url   = buildUrl(subscription)
      val posts = postsBySubreddit.getOrElse(name, List.empty)
      printSubscription((url, posts))
    }

    println("=======================")
  }
}
