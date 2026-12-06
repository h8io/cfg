package h8io.cfg.impl.yaml;

import static org.junit.Assert.assertEquals;

import h8io.cfg.Id;
import h8io.cfg.Node;
import java.net.URL;
import org.junit.Test;

/**
 * YAML called from Java, its URLs Java's varargs. In Java, and run by JUnit, so that Scala never reads the class: Scala
 * 2, compiling incrementally, cannot find the types nested in an object where the class says they are.
 */
public final class JavaTest {
  private static URL resource(String name) {
    return JavaTest.class.getClassLoader().getResource(name);
  }

  @Test
  public void varargs() {
    Node.IMap<Id.Root> root = YAML.apply(resource("base.yaml"), resource("override.yaml"));
    assertEquals("overridden", ((Node.IScalar<?>) root.apply("source")).value());
    assertEquals("12", ((Node.IScalar<?>) root.apply("property")).value());
  }
}
