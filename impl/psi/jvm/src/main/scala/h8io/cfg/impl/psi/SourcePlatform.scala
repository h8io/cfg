package h8io.cfg.impl.psi

import java.io.{ByteArrayOutputStream, File, FileNotFoundException, IOException, InputStream, OutputStream}
import java.net.{HttpURLConnection, JarURLConnection, URI, URL, URLConnection}
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.{ScheduledThreadPoolExecutor, TimeUnit}
import java.util.jar.JarFile
import java.util.zip.ZipFile
import scala.util.control.NonFatal

/** The JVM's part of [[Source]]: sources read from URLs. */
private[psi] trait SourcePlatform {

  /** How long reading a URL waits for a connection, in milliseconds. */
  def ConnectTimeout: Int = 10000

  /** How long reading a URL waits for its next bytes, in milliseconds. */
  def ReadTimeout: Int = 30000

  /** Reads `url` as UTF-8, under the load's `budget`: an unreadable source and one that is not UTF-8 are errors, and so
    * is one that keeps the connection or its next bytes waiting past the timeouts; nothing when the budget is gone, by
    * this read or one before it, which the budget holds as its error.
    */
  def read(
      name: String,
      url: URL,
      budget: ReadBudget,
      connectTimeout: Int = ConnectTimeout,
      readTimeout: Int = ReadTimeout): Either[PsiError, Option[Source]] =
    bytes(name, url, budget, connectTimeout, readTimeout) match {
      case Right(Some(bytes)) => Source.decode(name, bytes).map(source =>
          Some(new Source(name, source.text, Some(url), key(url))))
      case Right(None) => Right(None)
      case Left(e) => Left(SourceUnreadable(name, e))
    }

  /** The bytes at `url`, read as [[read]] reads a source, named `name` in the budget's errors: nothing when the budget
    * is gone, by this read or one before it; what made it unreadable otherwise.
    */
  def bytes(
      name: String,
      url: URL,
      budget: ReadBudget,
      connectTimeout: Int = ConnectTimeout,
      readTimeout: Int = ReadTimeout): Either[IOException, Option[Array[Byte]]] =
    if (budget.exhausted) Right(None)
    else
      try Right(Some(new Reading(name, budget, connectTimeout, readTimeout).bytes(url)))
      catch {
        case _: ReadBudget.Exceeded => Right(None)
        // a wait the time left cut short, or a connection cut when the time was gone, which fails the read
        case e: IOException =>
          try {
            val _ = budget.timeout(name, readTimeout)
            Left(e)
          } catch { case _: ReadBudget.Exceeded => Right(None) }
      }

  /** A connection to `url`, not yet made, with the timeouts set: a URL connection has none of its own, and a server
    * that never answers would hold the load forever.
    */
  def connect(url: URL, connectTimeout: Int = ConnectTimeout, readTimeout: Int = ReadTimeout): URLConnection = {
    val connection = url.openConnection()
    connection.setConnectTimeout(connectTimeout)
    connection.setReadTimeout(readTimeout)
    connection
  }

  /** What cuts an HTTP connection when the time of its load is gone: one thread for every load, there only while a cut
    * is waiting.
    */
  private val cutter: ScheduledThreadPoolExecutor = {
    val executor = new ScheduledThreadPoolExecutor(
      1,
      (task: Runnable) => {
        val thread = new Thread(task, "psi-read-time")
        thread.setDaemon(true)
        thread
      })
    executor.setKeepAliveTime(1, TimeUnit.SECONDS)
    executor.allowCoreThreadTimeOut(true)
    executor.setRemoveOnCancelPolicy(true)
    executor
  }

  /** Reading the source `name`, every byte counted against `budget` and every wait cut to the time it has left. A
    * connection takes its timeouts once, when it is made, so a wait already begun runs its course: an HTTP connection,
    * which waits for its headers as long as they keep coming, is cut when the time is gone; on any other the time may
    * be gone past by one wait, at most the read timeout. The read then fails all the same.
    */
  private final class Reading(name: String, budget: ReadBudget, connectTimeout: Int, readTimeout: Int) {
    def bytes(url: URL): Array[Byte] =
      if (url.getProtocol == "jar") entry(url)
      else {
        val out = new ByteArrayOutputStream
        fetch(url, out)
        out.toByteArray
      }

    /** Copies what `url` gives to `out`. */
    private def fetch(url: URL, out: OutputStream): Unit = {
      val connection = connect(url, budget.timeout(name, connectTimeout), budget.timeout(name, readTimeout))
      val cut = connection match {
        case http: HttpURLConnection =>
          Some(cutter.schedule((() => http.disconnect()): Runnable, budget.left, TimeUnit.NANOSECONDS))
        case _ => None
      }
      try {
        val stream = connection.getInputStream
        try copy(stream, out)
        finally stream.close()
      } finally cut.foreach(_.cancel(false))
    }

    /** Copies `in` to `out` a buffer at a time, counting each and looking at the time before each wait and after the
      * last: the wait that found the end may have gone past it.
      */
    private def copy(in: InputStream, out: OutputStream): Unit = {
      val buffer = new Array[Byte](8192)
      var n = in.read(buffer)
      while (n >= 0) {
        budget.count(name, n)
        out.write(buffer, 0, n)
        val _ = budget.timeout(name, readTimeout)
        n = in.read(buffer)
      }
      val _ = budget.timeout(name, readTimeout)
    }

    /** The entry of a jar `url` names, read from the jar itself rather than through the connection a `jar:` URL opens:
      * that one keeps a jar it opened in the JVM's cache, and gives every later load what the jar held then, and
      * fetches a remote jar with no timeouts at all. A remote jar is fetched whole into a temporary file, as the JVM
      * does, every byte of it counted.
      */
    private def entry(url: URL): Array[Byte] = {
      // opening no connection: a `JarURLConnection` parses the URL, and connects only once asked to
      val connection = url.openConnection().asInstanceOf[JarURLConnection]
      val name = Option(connection.getEntryName).getOrElse(throw new IOException(url.toString + " names no entry"))
      val archive = connection.getJarFileURL
      if (archive.getProtocol == "file") {
        val file =
          try path(archive).toFile
          catch { case e: IllegalArgumentException => throw new IOException(archive.toString + " is no path", e) }
        fromJar(file, name, url)
      } else {
        val temporary = Files.createTempFile("psi", ".jar")
        try {
          val out = Files.newOutputStream(temporary)
          try fetch(archive, out)
          finally out.close()
          fromJar(temporary.toFile, name, url)
        } finally {
          // a copy that cannot be deleted, as a file still held open on some systems, is left behind rather than its
          // failure taking the place of the read's outcome
          val _ = temporary.toFile.delete()
        }
      }
    }

    /** The entry `name` of the jar `file`; one not there is not found, as the JVM reports it. */
    private def fromJar(file: File, name: String, url: URL): Array[Byte] = {
      val jar = open(file, url)
      try {
        val found =
          Option(jar.getEntry(name)).getOrElse(throw new FileNotFoundException(url.toString + " is not found"))
        val stream = jar.getInputStream(found)
        val out = new ByteArrayOutputStream
        try copy(stream, out)
        finally stream.close()
        out.toByteArray
      } finally jar.close()
    }
  }

  /** The path of a `file:` URL, with no fragment: a `file:` URL is read with its fragment ignored, and a jar's, as a
    * `JarURLConnection` gives it, has the fragment of the `jar:` URL, neither naming a part of the path. A `file:` URL
    * with a host, `file://host/x`, is no path: an `IllegalArgumentException`.
    */
  private[psi] def path(file: URL): Path = Paths.get(URI.create(file.toString.takeWhile(_ != '#')))

  /** The jar `file` that the `jar:` URL `url` names, opened as the JVM opens it: as of the version the JVM runs when
    * the URL ends in `#runtime`, a multi-release jar giving the entry of that version, and as of its base otherwise.
    */
  private[psi] def open(file: File, url: URL): JarFile =
    new JarFile(
      file,
      true,
      ZipFile.OPEN_READ,
      if (url.getRef == "runtime") JarFile.runtimeVersion else JarFile.baseVersion)

  /** The key of a source read from `url`: its URI normalized, a file's real path; the URL as it is written when it is
    * no URI, or the file is no longer there.
    */
  def key(url: URL): String =
    try {
      val uri = url.toURI.normalize
      if (uri.getScheme == "file") path(url).toRealPath().toString else uri.toString
    } catch { case NonFatal(_) => url.toString }

}

private[psi] object SourcePlatform {

  /** Where a source is read from. */
  type URL = java.net.URL
}
