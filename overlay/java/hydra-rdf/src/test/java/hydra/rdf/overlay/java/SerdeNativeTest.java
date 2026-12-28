package hydra.rdf.overlay.java;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import hydra.core.overlay.java.util.Optional;
import hydra.rdf.syntax.Iri;
import hydra.rdf.syntax.LanguageTag;
import hydra.rdf.syntax.Literal;
import hydra.rdf.syntax.Node;
import hydra.rdf.syntax.Resource;
import hydra.rdf.syntax.Triple;
import java.io.StringReader;
import java.util.List;
import org.eclipse.rdf4j.model.Statement;
import org.eclipse.rdf4j.rio.RDFFormat;
import org.eclipse.rdf4j.rio.Rio;
import org.junit.jupiter.api.Test;

/** Tests for {@link SerdeNative} (#1048). */
public class SerdeNativeTest {
  private static final Iri XSD_STRING = new Iri("http://www.w3.org/2001/XMLSchema#string");
  private static final Iri LANG_STRING = new Iri("http://www.w3.org/1999/02/22-rdf-syntax-ns#langString");

  private static Triple triple(Iri predicate, Node object) {
    return new Triple(new Resource.Iri(new Iri("urn:s")), predicate, object);
  }

  @Test
  public void toNtriplesWritesNtriples() {
    Triple t = triple(new Iri("urn:p"), new Node.Literal(new Literal("x", XSD_STRING, Optional.none())));
    assertEquals(
        "<urn:s> <urn:p> \"x\"^^<http://www.w3.org/2001/XMLSchema#string> .\n",
        SerdeNative.toNtriples(List.of(t)));
  }

  @Test
  public void literalKeepsItsLanguageTag() {
    org.eclipse.rdf4j.model.Literal l =
        SerdeNative.literal(new Literal("hi", LANG_STRING, Optional.given(new LanguageTag("en"))));
    assertEquals(java.util.Optional.of("en"), l.getLanguage());
    assertEquals("hi", l.getLabel());
  }

  @Test
  public void iriWithAForbiddenCharacterIsRejected() {
    assertThrows(IllegalArgumentException.class, () -> SerdeNative.iri(new Iri("urn:key:a b")));
    assertThrows(IllegalArgumentException.class, () -> SerdeNative.iri(new Iri("urn:key:a\\b")));
  }

  @Test
  public void iriWithoutForbiddenCharactersIsWrittenUnchanged() {
    String text = SerdeNative.toNtriples(List.of(triple(new Iri("urn:key:a%20b"), new Node.Iri(new Iri("urn:o")))));
    assertEquals("<urn:s> <urn:key:a%20b> <urn:o> .\n", text);
  }

  @Test
  public void ntriplesOutputRoundTripsThroughAConformingParser() throws Exception {
    List<Triple> in = List.of(
        triple(new Iri("urn:p"), new Node.Literal(new Literal("hi", LANG_STRING, Optional.given(new LanguageTag("en-GB"))))),
        triple(new Iri("urn:q"), new Node.Literal(new Literal("a\"b", XSD_STRING, Optional.none()))));
    String text = SerdeNative.toNtriples(in);
    java.util.Set<Statement> parsed = new java.util.HashSet<>(
        org.eclipse.rdf4j.model.util.Models.stream(Rio.parse(new StringReader(text), "", RDFFormat.NTRIPLES))
            .collect(java.util.stream.Collectors.toList()));
    java.util.Set<Statement> expected = new java.util.HashSet<>();
    for (Triple t : in) {
      expected.add(SerdeNative.tripleToStatement(t));
    }
    assertEquals(expected, parsed);
  }
}
