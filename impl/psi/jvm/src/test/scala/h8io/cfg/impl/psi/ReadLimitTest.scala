package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.IOException
import java.net.{InetAddress, ServerSocket, URI, URL}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipOutputStream}
import scala.concurrent.duration.{Duration, DurationInt, FiniteDuration}

class ReadLimitTest extends AnyFlatSpec with Matchers {
  private def loader(bytes: Int, time: FiniteDuration = 60.seconds): PsiLoader =
    Psi.builder
      .withSystemProperties(Map.empty)
      .withReadLimit(bytes, time)
      .build
      .fold(e => fail(e.toString), identity)

  private def write(dir: Path, name: String, text: String): Path =
    Files.write(dir.resolve(name), text.getBytes(StandardCharsets.UTF_8))

  private def url(path: Path): URL = path.toUri.toURL

  private def errors(result: Either[PsiErrors, Node.IMap[Id.Root]]): List[PsiError] =
    result.fold(_.errors, root => fail(root.toString))

  "The read limit" should "be at least 0 bytes and a time not negative" in {
    Psi.builder.withReadLimit(0, Duration.Zero).build.isRight shouldBe true
    for ((bytes, time) <- List((-1, Duration.Zero), (0, (-1).millis), (-1, (-1).millis)))
      Psi.builder.withReadLimit(bytes, time).build shouldBe
        Left(PsiBuildErrors(::(InvalidReadLimit(bytes, time), Nil)))
  }

  it should "not count a source given as text" in {
    loader(0, Duration.Zero).parse("s", "a: 1").map(_.size) shouldBe Right(1)
  }

  "Reading" should "take as many bytes as the limit, and no more, the source that goes past reported alone" in {
    val dir = Files.createTempDirectory("psi")
    val (a, b) = (write(dir, "a.psi", "a: 1"), write(dir, "b.psi", "b: 2"))
    val missing = dir.resolve("missing.psi")
    loader(8)(url(a), url(b)).map(_.size) shouldBe Right(2)
    // what is read after the limit is dropped, not reported, a source not there among them
    errors(loader(7)(url(a), url(b), url(missing))) shouldBe List(ReadLimitExceeded(url(b).toString, 7))
  }

  it should "count a source as often as it is read" in {
    val dir = Files.createTempDirectory("psi")
    val common = write(dir, "common.psi", "x: 1")
    val main = write(dir, "main.psi", "a: #include(file: \"common\")\nb: #include(file: \"common\")")
    val size = Files.size(main).toInt
    loader(size + 8)(url(main)).map(_.size) shouldBe Right(2)
    errors(loader(size + 7)(url(main))) shouldBe List(ReadLimitExceeded(url(common).toString, size + 7))
  }

  it should "count the files #text reads" in {
    val dir = Files.createTempDirectory("psi")
    val token = write(dir, "token", "abcd")
    val main = write(dir, "main.psi", "a: #text(file: token)\nb: #text(file: token)")
    val size = Files.size(main).toInt
    loader(size + 8)(url(main)).map(_.size) shouldBe Right(2)
    errors(loader(size + 7)(url(main))) shouldBe List(ReadLimitExceeded(url(token).toString, size + 7))
  }

  it should "count the files #base64 reads" in {
    val dir = Files.createTempDirectory("psi")
    val key = write(dir, "key", "abcd")
    val main = write(dir, "main.psi", "a: #base64(file: key)\nb: #base64(file: key)")
    val size = Files.size(main).toInt
    loader(size + 8)(url(main)).map(_.size) shouldBe Right(2)
    errors(loader(size + 7)(url(main))) shouldBe List(ReadLimitExceeded(url(key).toString, size + 7))
  }

  it should "count the entry of a jar it reads, and the whole of a jar it fetches" in {
    val dir = Files.createTempDirectory("psi")
    val jar = dir.resolve("c.jar")
    val out = new ZipOutputStream(Files.newOutputStream(jar))
    try {
      out.putNextEntry(new ZipEntry("a.psi"))
      out.write("a: 1".getBytes(StandardCharsets.UTF_8))
      out.closeEntry()
    } finally out.close()
    val entry = URI.create("jar:" + url(jar).toString + "!/a.psi").toURL
    loader(4)(entry).map(_.size) shouldBe Right(1)
    errors(loader(3)(entry)) shouldBe List(ReadLimitExceeded(entry.toString, 3))
  }

  "Includes of includes, ten each and six deep" should "go past the default byte limit, not run out of memory" in {
    // the source at the bottom large, so that the byte limit is reached in a hundred reads or so, and long before the
    // time, however slow the machine: tiny sources reach it only after tens of thousands, and the time may come first
    val dir = Files.createTempDirectory("psi")
    write(dir, "f0.psi", "x: " + "y" * 100000)
    for (i <- 1 to 6)
      write(
        dir,
        "f" + i.toString + ".psi",
        (0 until 10).map(k => "k" + k.toString + ": #include(file: \"f" + (i - 1).toString + "\")").mkString("\n"))
    errors(loader(ReadBudget.DefaultBytes, 1.hour)(url(dir.resolve("f6.psi")))).map(_.getClass) shouldBe
      List(classOf[ReadLimitExceeded])
  }

  "A load" should "stop reading once its time is gone, the source being read reported alone" in {
    val dir = Files.createTempDirectory("psi")
    val a = write(dir, "a.psi", "a: 1")
    errors(loader(100, Duration.Zero)(url(a), url(a))) shouldBe List(ReadTimeExceeded(url(a).toString, Duration.Zero))
    // a server that takes the connection and never answers, its wait cut to the time left
    val server = new ServerSocket(0, 50, InetAddress.getLoopbackAddress)
    try {
      val base = "http://127.0.0.1:" + server.getLocalPort.toString + "/"
      for (target <- List(base + "a.psi", "jar:" + base + "c.jar!/a.psi")) {
        val time = 300.millis
        val started = System.nanoTime
        errors(loader(100, time)(URI.create(target).toURL)) shouldBe List(ReadTimeExceeded(target, time))
        (System.nanoTime - started) should be < 10000000000L
      }
    } finally server.close()
  }

  it should "fail a read whose last wait, finding the end, went past the time" in {
    // each wait within the read timeout the connection was made with, the end found after the time is gone
    val server = new ServerSocket(0, 50, InetAddress.getLoopbackAddress)
    val serving = new Thread(() => {
      val socket = server.accept()
      try {
        val out = socket.getOutputStream
        out.write("HTTP/1.0 200 OK\r\n\r\n".getBytes(StandardCharsets.US_ASCII))
        out.flush()
        Thread.sleep(200)
        out.write("a: 1\n".getBytes(StandardCharsets.US_ASCII))
        out.flush()
        Thread.sleep(250)
      } finally socket.close()
    })
    serving.start()
    try {
      val target = "http://127.0.0.1:" + server.getLocalPort.toString + "/a.psi"
      val time = 300.millis
      errors(loader(100, time)(URI.create(target).toURL)) shouldBe List(ReadTimeExceeded(target, time))
    } finally {
      serving.join()
      server.close()
    }
  }

  it should "cut an HTTP connection whose headers keep coming past the time" in {
    // every byte of the header within the read timeout, the headers never ending before the time is gone
    val server = new ServerSocket(0, 50, InetAddress.getLoopbackAddress)
    val serving = new Thread(() => {
      val socket = server.accept()
      try {
        val out = socket.getOutputStream
        out.write("HTTP/1.0 200 OK\r\nX: ".getBytes(StandardCharsets.US_ASCII))
        (1 to 100).foreach { _ =>
          out.write('a'.toInt)
          out.flush()
          Thread.sleep(50)
        }
      } catch { case _: IOException => () } // the connection cut
      finally socket.close()
    })
    serving.start()
    try {
      val target = "http://127.0.0.1:" + server.getLocalPort.toString + "/a.psi"
      val time = 200.millis
      val started = System.nanoTime
      errors(loader(100, time)(URI.create(target).toURL)) shouldBe List(ReadTimeExceeded(target, time))
      (System.nanoTime - started) should be < 1000000000L
    } finally {
      serving.join()
      server.close()
    }
  }

  it should "take the longest time a FiniteDuration holds" in {
    val a = write(Files.createTempDirectory("psi"), "a.psi", "a: 1")
    loader(100, Duration.fromNanos(Long.MaxValue))(url(a)).map(_.size) shouldBe Right(1)
  }
}
