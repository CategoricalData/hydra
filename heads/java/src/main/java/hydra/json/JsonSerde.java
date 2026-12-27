package hydra.json;

import com.cedarsoftware.util.io.JsonWriter;
import hydra.core.coders.Coder;
import hydra.core.json.model.Value;
import hydra.core.overlay.java.util.Either;

import hydra.core.overlay.java.util.ConsList;
import hydra.core.overlay.java.util.Pair;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * A bidirectional coder between Hydra's native JSON values and strings (via json-io).
 */
public class JsonSerde extends Coder<Value, String, String> {
    private static final Map<String, Object> WRITER_ARGS = new HashMap<String, Object>() {{
        put(JsonWriter.TYPE, false);
        put(JsonWriter.PRETTY_PRINT, false);
    }};

    /**
     * Constructs a new JsonSerde.
     */
    public JsonSerde() {
        super(JsonSerde::encode, JsonSerde::decode);
    }

    /**
     * Encode a JSON value to a string.
     *
     * @param value the JSON value to encode
     * @return an Either containing the encoded string or an error message
     */
    public static Either<String, String> encode(Value value) {
        Either<String, Object> ioResult = JsonIoCoder.encode(value);
        if (ioResult.isLeft()) {
            return Either.left(((Either.Left<String, Object>) ioResult).value);
        }
        Object raw = ((Either.Right<String, Object>) ioResult).value;
        return Either.right(JsonWriter.objectToJson(JsonIoCoder.normalizeEncoded(raw), WRITER_ARGS));
    }

    /**
     * Decode a JSON value from a string.
     * The text is parsed directly into plain values; no key has special meaning and no class is ever
     * instantiated from the document.
     *
     * @param value the string to decode
     * @return an Either containing the decoded JSON value or an error message
     */
    public static Either<String, Value> decode(String value) {
        try {
            Parser parser = new Parser(value);
            Value result = parser.parseValue(0);
            parser.skipWhitespace();
            if (parser.pos != value.length()) {
                return Either.left("JSON parse error: unexpected trailing content at " + parser.pos);
            }
            return Either.right(result);
        } catch (IllegalArgumentException e) {
            return Either.left("JSON parse error: " + e.getMessage());
        }
    }

    // A strict RFC 8259 parser: no trailing commas, no comments, no NaN or Infinity, no leading zeros,
    // no control characters in strings, and nothing after the value but whitespace. Containers may nest
    // at most MAX_DEPTH levels deep (deeper input is a parse error, never a stack overflow). It replaces
    // json-io's reader, which instantiates classes named by the document and reserves keys such as
    // "@type" for itself; here every key is ordinary data and no class is ever instantiated.
    private static final class Parser {
        private static final int MAX_DEPTH = 512;
        private final String text;
        int pos = 0;

        Parser(String text) {
            this.text = text;
        }

        void skipWhitespace() {
            while (pos < text.length() && " \t\n\r".indexOf(text.charAt(pos)) >= 0) {
                pos++;
            }
        }

        private IllegalArgumentException error(String message) {
            return new IllegalArgumentException(message + " at " + pos);
        }

        private void expect(String literal) {
            if (!text.startsWith(literal, pos)) {
                throw error("expected " + literal);
            }
            pos += literal.length();
        }

        Value parseValue(int depth) {
            if (depth > MAX_DEPTH) {
                throw error("nesting too deep");
            }
            skipWhitespace();
            if (pos >= text.length()) {
                throw error("unexpected end of input");
            }
            char c = text.charAt(pos);
            switch (c) {
                case '{':
                    return parseObject(depth);
                case '[':
                    return parseArray(depth);
                case '"':
                    return new Value.String_(parseString());
                case 't':
                    expect("true");
                    return new Value.Boolean_(true);
                case 'f':
                    expect("false");
                    return new Value.Boolean_(false);
                case 'n':
                    expect("null");
                    return new Value.Null();
                default:
                    return parseNumber();
            }
        }

        private Value parseObject(int depth) {
            pos++;
            Map<String, Value> fields = new LinkedHashMap<>();
            skipWhitespace();
            if (pos < text.length() && text.charAt(pos) == '}') {
                pos++;
            } else {
                while (true) {
                    skipWhitespace();
                    if (pos >= text.length() || text.charAt(pos) != '"') {
                        throw error("expected a string key");
                    }
                    String key = parseString();
                    skipWhitespace();
                    expect(":");
                    fields.put(key, parseValue(depth + 1));
                    skipWhitespace();
                    if (pos < text.length() && text.charAt(pos) == ',') {
                        pos++;
                    } else {
                        expect("}");
                        break;
                    }
                }
            }
            List<Pair<String, Value>> pairs = new ArrayList<>();
            for (Map.Entry<String, Value> entry : fields.entrySet()) {
                pairs.add(new Pair<>(entry.getKey(), entry.getValue()));
            }
            return new Value.Object_(ConsList.fromList(pairs));
        }

        private Value parseArray(int depth) {
            pos++;
            List<Value> items = new ArrayList<>();
            skipWhitespace();
            if (pos < text.length() && text.charAt(pos) == ']') {
                pos++;
            } else {
                while (true) {
                    items.add(parseValue(depth + 1));
                    skipWhitespace();
                    if (pos < text.length() && text.charAt(pos) == ',') {
                        pos++;
                    } else {
                        expect("]");
                        break;
                    }
                }
            }
            return new Value.Array(ConsList.fromList(items));
        }

        private String parseString() {
            pos++;
            StringBuilder sb = new StringBuilder();
            while (true) {
                if (pos >= text.length()) {
                    throw error("unterminated string");
                }
                char c = text.charAt(pos++);
                if (c == '"') {
                    return sb.toString();
                }
                if (c < 0x20) {
                    throw error("control character in string");
                }
                if (c != '\\') {
                    sb.append(c);
                    continue;
                }
                if (pos >= text.length()) {
                    throw error("unterminated escape");
                }
                char e = text.charAt(pos++);
                switch (e) {
                    case '"': sb.append('"'); break;
                    case '\\': sb.append('\\'); break;
                    case '/': sb.append('/'); break;
                    case 'b': sb.append('\b'); break;
                    case 'f': sb.append('\f'); break;
                    case 'n': sb.append('\n'); break;
                    case 'r': sb.append('\r'); break;
                    case 't': sb.append('\t'); break;
                    case 'u':
                        if (pos + 4 > text.length()) {
                            throw error("bad unicode escape");
                        }
                        try {
                            sb.append((char) Integer.parseInt(text.substring(pos, pos + 4), 16));
                        } catch (NumberFormatException ex) {
                            throw error("bad unicode escape");
                        }
                        pos += 4;
                        break;
                    default:
                        throw error("bad escape");
                }
            }
        }

        private static boolean isDigit(char c) {
            return c >= '0' && c <= '9';
        }

        private Value parseNumber() {
            int start = pos;
            if (pos < text.length() && text.charAt(pos) == '-') {
                pos++;
            }
            int digitsStart = pos;
            if (pos < text.length() && text.charAt(pos) == '0') {
                pos++;
            } else {
                while (pos < text.length() && isDigit(text.charAt(pos))) {
                    pos++;
                }
            }
            if (pos == digitsStart) {
                throw error("unexpected character");
            }
            if (pos < text.length() && text.charAt(pos) == '.') {
                pos++;
                int fracStart = pos;
                while (pos < text.length() && isDigit(text.charAt(pos))) {
                    pos++;
                }
                if (pos == fracStart) {
                    throw error("bad number");
                }
            }
            if (pos < text.length() && (text.charAt(pos) == 'e' || text.charAt(pos) == 'E')) {
                pos++;
                if (pos < text.length() && (text.charAt(pos) == '+' || text.charAt(pos) == '-')) {
                    pos++;
                }
                int expStart = pos;
                while (pos < text.length() && isDigit(text.charAt(pos))) {
                    pos++;
                }
                if (pos == expStart) {
                    throw error("bad number");
                }
            }
            double d = Double.parseDouble(text.substring(start, pos));
            if (Double.isInfinite(d)) {
                throw error("number out of range");
            }
            return new Value.Number_(BigDecimal.valueOf(d));
        }
    }
}
