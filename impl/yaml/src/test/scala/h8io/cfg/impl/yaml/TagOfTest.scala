package h8io.cfg.impl.yaml

import h8io.cfg.impl.yaml.context.*
import h8io.cfg.impl.yaml.Nodes.tagOf
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TagOfTest extends AnyFlatSpec with Matchers {
  "tagOf" should "return the name of the tag written on a scalar, a sequence and a mapping" in {
    val config = yaml"""
scalar: !!int 42
sequence: !identifiers [1]
mapping: !postgres {host: localhost}
"""
    tagOf(config) shouldBe None
    tagOf(valueOf(config, "scalar")).map(_.name) shouldBe Some("tag:yaml.org,2002:int")
    tagOf(valueOf(config, "sequence")).map(_.name) shouldBe Some("identifiers")
    tagOf(valueOf(config, "mapping")).map(_.name) shouldBe Some("postgres")
  }

  it should "locate the tag at its node, snakeyaml-engine marking no position of its own for it" in {
    val node = valueOf(yaml"key: !postgres {host: localhost}", "key")
    tagOf(node).map(_.location) shouldBe Some(LocationImpl(node))
  }

  it should "return no tags when the resolver inferred the tag" in {
    val config = yaml"""
scalar: 42
sequence: [1]
mapping: {host: localhost}
nothing: ~
"""
    tagOf(valueOf(config, "scalar")) shouldBe None
    tagOf(valueOf(config, "sequence")) shouldBe None
    tagOf(valueOf(config, "mapping")) shouldBe None
    tagOf(valueOf(config, "nothing")) shouldBe None
  }

  it should "return no tags for the non-specific tag" in {
    val config = yaml"""
scalar: ! "42"
sequence: ! [1]
mapping: ! {host: localhost}
"""
    tagOf(valueOf(config, "scalar")) shouldBe None
    tagOf(valueOf(config, "sequence")) shouldBe None
    tagOf(valueOf(config, "mapping")) shouldBe None
  }

  it should "drop the leading ! of a local tag, so that it gives the same name as a verbatim one" in {
    val config = yaml"""
local: !postgres {host: localhost}
verbatim: !<postgres> {host: localhost}
"""
    tagOf(valueOf(config, "local")).map(_.name) shouldBe Some("postgres")
    tagOf(valueOf(config, "verbatim")).map(_.name) shouldBe Some("postgres")
  }

  it should "return the tag of the document root" in {
    tagOf(yaml"!postgres {host: localhost}").map(_.name) shouldBe Some("postgres")
  }

  it should "return the tag of the anchor for an alias" in {
    val config = yaml"""
anchored: !postgres &db {host: localhost}
alias: *db
"""
    valueOf(config, "alias") should be theSameInstanceAs valueOf(config, "anchored")
    tagOf(valueOf(config, "alias")).map(_.name) shouldBe Some("postgres")
  }
}
