package h8io.cfg.impl.yaml

import h8io.cfg.impl.yaml.Nodes.{compose, settings, wrap}
import h8io.cfg.impl.yaml.context.*
import h8io.cfg.{Id, Node}
import org.scalatest.Inside
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.snakeyaml.engine.v2.exceptions.YamlEngineException

import java.io.ByteArrayInputStream
import java.nio.file.Files

class YAMLTest extends AnyFlatSpec with Matchers with Inside {
  "YAML" should "return an empty root map for an empty URL list" in {
    val cfg = YAML()
    cfg shouldBe empty
    cfg("anything") shouldBe Node.None(Id.Key("anything", Id.Root), cfg.location)
    cfg.location.description shouldBe LocationImpl.Unknown
  }

  it should "return an empty root map for an empty document" in {
    YAML(resource("empty.yaml")) shouldBe empty
  }

  it should "read from a single URL" in {
    val cfg = YAML(resource("base.yaml"))
    cfg("base-config") should matchPattern { case Node.Scalar(Id.Key("base-config", Id.Root), None, "true", _) => }
    cfg("override-config") shouldBe Node.None(Id.Key("override-config", Id.Root), cfg.location)
    cfg("source") should matchPattern { case Node.Scalar(Id.Key("source", Id.Root), None, "base", _) => }
    cfg("property") should matchPattern { case Node.Scalar(Id.Key("property", Id.Root), None, "12", _) => }
    cfg("nullable") should matchPattern { case Node.Null(Id.Key("nullable", Id.Root), None, _) => }
    inside(cfg("server")) { case server: Node.IMap[?] =>
      server("port") should matchPattern { case Node.Scalar(_, None, "8080", _) => }
      server("secure") shouldBe Node.None(Id.Key("secure", Id.Key("server", Id.Root)), server.location)
    }
  }

  it should "name the URL in the location of every node it reads" in {
    val url = resource("base.yaml")
    inside(YAML(url)("property")) { case Node.Scalar(_, None, "12", location) =>
      location.description shouldBe s"${url.toString}: 3:11"
    }
  }

  it should "overlay two URLs, the last one winning" in {
    val cfg = YAML(resource("base.yaml"), resource("override.yaml"))
    cfg("base-config") should matchPattern { case Node.Scalar(Id.Key("base-config", Id.Root), None, "true", _) => }
    cfg("override-config") should matchPattern {
      case Node.Scalar(Id.Key("override-config", Id.Root), None, "true", _) =>
    }
    cfg("source") should matchPattern { case Node.Scalar(Id.Key("source", Id.Root), None, "overridden", _) => }
    cfg("property") should matchPattern { case Node.Scalar(Id.Key("property", Id.Root), None, "12", _) => }
    cfg("nullable") should matchPattern { case Node.Scalar(Id.Key("nullable", Id.Root), None, "non-null", _) => }
    inside(cfg("server")) { case server: Node.IMap[?] =>
      server("host") should matchPattern { case Node.Scalar(_, None, "localhost", _) => }
      server("port") should matchPattern { case Node.Scalar(_, None, "9090", _) => }
      server("secure") should matchPattern { case Node.Scalar(_, None, "true", _) => }
    }
    inside(cfg("hosts")) { case hosts: Node.ISeq[?] => hosts.size shouldBe 1 }
  }

  it should "report the tags written in the source" in {
    val cfg = YAML(resource("tags.yaml"))
    cfg("plain") should matchPattern { case Node.Scalar(Id.Key("plain", Id.Root), None, "42", _) => }
    cfg("tagged") should matchPattern {
      case Node.Scalar(Id.Key("tagged", Id.Root), tags, "42", _) if tags.map(_.name) == Some("tag:yaml.org,2002:int") =>
    }
    cfg("non-specific") should matchPattern { case Node.Scalar(Id.Key("non-specific", Id.Root), None, "42", _) => }
    cfg("storage").asInstanceOf[Node.ISome[Id.Key]].tag.map(_.name) shouldBe Some("postgres")
    cfg("ids").asInstanceOf[Node.ISome[Id.Key]].tag.map(_.name) shouldBe Some("identifiers")
  }

  it should "reject a document that is not rooted at a mapping" in {
    val url = resource("root-seq.yaml")
    the[YamlEngineException] thrownBy YAML(url) should have message
      s"A configuration root must be a mapping, SEQUENCE found at ${url.toString}: 1:1"
  }

  it should "reject a document that is not rooted at a mapping before overlaying it" in {
    val url = resource("root-seq.yaml")
    the[YamlEngineException] thrownBy YAML(resource("port.yaml"), url, resource("host.yaml")) should have message
      s"A configuration root must be a mapping, SEQUENCE found at ${url.toString}: 1:1"
  }

  it should "reject a document that an alias makes contain itself, before overlaying it" in {
    val url = resource("cyclic.yaml")
    the[YamlEngineException] thrownBy YAML(resource("port.yaml"), url, url) should have message
      s"An alias makes the MAPPING at ${url.toString}: 1:1 contain itself"
  }

  it should "fail on a server that never answers, after the read timeout, and read with the timeouts given" in {
    // the connection is taken by the backlog and never answered
    val server = new java.net.ServerSocket(0, 50, java.net.InetAddress.getLoopbackAddress)
    try {
      val url = java.net.URI.create("http://127.0.0.1:" + server.getLocalPort.toString + "/a.yaml").toURL
      val started = System.nanoTime
      a[java.net.SocketTimeoutException] should be thrownBy YAML.load(Seq(url), 1000, 200)
      (System.nanoTime - started) should be < 10000000000L
    } finally server.close()
    YAML.load(Seq(resource("base.yaml")), 1000, 1000)("source") should matchPattern {
      case Node.Scalar(_, None, "base", _) =>
    }
    (YAML.ConnectTimeout, YAML.ReadTimeout) shouldBe ((10000, 30000))
  }

  it should "throw what fails reading a source as it is composed, not wrapped" in {
    // the headers and the start of the body sent, and the rest never, the connection held open till the load is done
    val server = new java.net.ServerSocket(0, 50, java.net.InetAddress.getLoopbackAddress)
    val done = new java.util.concurrent.CountDownLatch(1)
    val answering = new Thread(() => {
      val socket = server.accept()
      try {
        socket.getOutputStream.write("HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\na: 1\n".getBytes("UTF-8"))
        socket.getOutputStream.flush()
        done.await()
      } finally socket.close()
    })
    answering.start()
    try {
      val url = java.net.URI.create("http://127.0.0.1:" + server.getLocalPort.toString + "/a.yaml").toURL
      a[java.net.SocketTimeoutException] should be thrownBy YAML.load(Seq(url), 1000, 200)
    } finally {
      done.countDown()
      server.close()
      answering.join()
    }
  }

  it should "read a byte order mark that comes split across reads" in {
    def read(bytes: Array[Byte]): String = {
      // one byte a read
      val stream = new ByteArrayInputStream(bytes) {
        override def read(buffer: Array[Byte], from: Int, length: Int): Int =
          super.read(buffer, from, math.min(length, 1))
      }
      wrap(Id.Root, compose(settings("x.yaml"), YAML.reader(stream))).toString
    }
    List("UTF-8", "UTF-16LE", "UTF-16BE", "UTF-32LE", "UTF-32BE").foreach { encoding =>
      withClue(encoding)(read("\uFEFFa: b\n".getBytes(encoding)) shouldBe "a: b\n")
    }
    read("a: b\n".getBytes("UTF-8")) shouldBe "a: b\n"
    read("a: \u00e9\n".getBytes("UTF-8")) shouldBe "a: \u00e9\n"
    read("{}".getBytes("UTF-8")) shouldBe "{}\n"
    read(Array.emptyByteArray) shouldBe "{}\n"
  }

  it should "fail on a source whose bytes are no text as on one that cannot be parsed" in {
    val file = Files.createTempFile("cfg-yaml", ".yaml")
    try {
      Files.write(file, Array[Byte]('a', ':', ' ', 0xc3.toByte, 0x28))
      a[YamlEngineException] should be thrownBy YAML(file.toUri.toURL)
    } finally Files.delete(file)
  }
}
