package hydra.rdf.overlay.java;

import hydra.rdf.syntax.Description;
import hydra.rdf.syntax.Graph;
import hydra.rdf.syntax.Node;
import hydra.rdf.syntax.Triple;
import java.io.ByteArrayOutputStream;
import java.util.Collection;
import java.util.List;
import java.util.stream.Collectors;
import org.eclipse.rdf4j.model.BNode;
import org.eclipse.rdf4j.model.IRI;
import org.eclipse.rdf4j.model.Literal;
import org.eclipse.rdf4j.model.Resource;
import org.eclipse.rdf4j.model.Statement;
import org.eclipse.rdf4j.model.Value;
import org.eclipse.rdf4j.model.ValueFactory;
import org.eclipse.rdf4j.model.impl.SimpleValueFactory;
import org.eclipse.rdf4j.rio.RDFFormat;
import org.eclipse.rdf4j.rio.Rio;

/**
 * RDF4j-based serialization for Hydra RDF graphs.
 */
public interface SerdeNative {
  /** Value factory for creating RDF4j values. */
  ValueFactory valueFactory = SimpleValueFactory.getInstance();

  /**
   * Serialize a list of RDF descriptions to N-Triples format.
   *
   * @param descriptions the list of RDF descriptions to serialize
   * @return the serialized N-Triples string
   */
  static String toNtriples(List<Description> descriptions) {
    List<Triple> triples = descriptions.stream().flatMap(
        description -> description.graph.value.stream()).collect(Collectors.toList());
    return SerdeNative.toNtriples(triples);
  }

  /**
   * Serialize an RDF graph to N-Triples format.
   *
   * @param graph the RDF graph to serialize
   * @return the serialized N-Triples string
   */
  static String toNtriples(Graph graph) {
    return toNtriples(graph.value);
  }

  /**
   * Serialize a collection of RDF triples to N-Triples format.
   *
   * @param triples the collection of RDF triples to serialize
   * @return the serialized N-Triples string
   */
  static String toNtriples(Collection<Triple> triples) {
    ByteArrayOutputStream bos = new ByteArrayOutputStream();
    List<Statement> model = triples.stream().map(SerdeNative::tripleToStatement).collect(Collectors.toList());
    Rio.write(model, bos, RDFFormat.NTRIPLES);

    return bos.toString();
  }

  /**
   * Convert a Hydra blank node to its RDF4j equivalent.
   *
   * @param r the Hydra blank node
   * @return the RDF4j BNode
   */
  static BNode bnode(hydra.rdf.syntax.BlankNode r) {
    return valueFactory.createBNode(r.value);
  }

  /**
   * Convert a Hydra IRI to its RDF4j equivalent. RDF4j's N-Triples writer does not write UCHAR escapes: it
   * percent-encodes the characters that the IRIREF production forbids, which changes the IRI itself. This method
   * therefore rejects an IRI containing such a character (controls, space, and {@code <>"{}|^`\\}) instead of
   * writing a different IRI; the generated serializer, {@code hydra.rdf.serde}, writes UCHAR escapes for them.
   *
   * @param r the Hydra IRI
   * @return the RDF4j IRI
   * @throws IllegalArgumentException if the IRI contains a character that N-Triples forbids in an IRI
   */
  static IRI iri(hydra.rdf.syntax.Iri r) {
    for (int i = 0; i < r.value.length(); i++) {
      char c = r.value.charAt(i);
      if (c <= 0x20 || "<>\"{}|^`\\".indexOf(c) >= 0) {
        throw new IllegalArgumentException(
            "IRI contains a character that N-Triples forbids in an IRI (U+" + String.format("%04X", (int) c) + "): "
            + r.value);
      }
    }
    return valueFactory.createIRI(r.value);
  }

  /**
   * Convert a Hydra RDF literal to its RDF4j equivalent. A language tag, when present, yields an
   * rdf:langString literal carrying that tag; otherwise the literal is typed by its datatype IRI.
   *
   * @param r the Hydra RDF literal
   * @return the RDF4j Literal
   */
  static Literal literal(hydra.rdf.syntax.Literal r) {
    if (r.languageTag.isGiven()) {
      return valueFactory.createLiteral(r.lexicalForm, r.languageTag.fromGiven().value);
    }
    return valueFactory.createLiteral(r.lexicalForm, iri(r.datatypeIri));
  }

  /**
   * Convert a Hydra RDF resource to its RDF4j equivalent.
   *
   * @param r the Hydra RDF resource
   * @return the RDF4j Resource
   */
  static Resource resource(hydra.rdf.syntax.Resource r) {
    return r.accept(new hydra.rdf.syntax.Resource.Visitor<Resource>() {
      @Override
      public Resource visit(hydra.rdf.syntax.Resource.Iri instance) {
        return iri(instance.value);
      }

      @Override
      public Resource visit(hydra.rdf.syntax.Resource.Bnode instance) {
        return bnode(instance.value);
      }
    });
  }

  /**
   * Convert a Hydra RDF triple to its RDF4j Statement equivalent.
   *
   * @param triple the Hydra RDF triple
   * @return the RDF4j Statement
   */
  static Statement tripleToStatement(Triple triple) {
    Resource subj = resource(triple.subject);
    IRI pred = iri(triple.predicate);
    Value obj = value(triple.object);
    return valueFactory.createStatement(subj, pred, obj);
  }

  /**
   * Convert a Hydra RDF node to its RDF4j Value equivalent.
   *
   * @param r the Hydra RDF node
   * @return the RDF4j Value
   */
  static Value value(hydra.rdf.syntax.Node r) {
    return r.accept(new Node.Visitor<Value>() {
      @Override
      public Value visit(Node.Iri instance) {
        return iri(instance.value);
      }

      @Override
      public Value visit(Node.Bnode instance) {
        return bnode(instance.value);
      }

      @Override
      public Value visit(Node.Literal instance) {
        return literal(instance.value);
      }
    });
  }
}
