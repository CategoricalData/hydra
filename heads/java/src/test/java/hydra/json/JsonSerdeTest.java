package hydra.json;

import hydra.core.json.model.Value;
import hydra.core.overlay.java.util.Either;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertTrue;

public class JsonSerdeTest {
    private static Value decodeOk(String text) {
        Either<String, Value> result = JsonSerde.decode(text);
        assertTrue(result.isRight(), "expected success for " + text);
        return ((Either.Right<String, Value>) result).value;
    }

    @Test
    public void rootKinds() {
        assertInstanceOf(Value.Object_.class, decodeOk("{\"a\":[1,\"x\",null,true]}"));
        assertInstanceOf(Value.Array.class, decodeOk("[\"x\"]"));
        assertInstanceOf(Value.String_.class, decodeOk("\"x\""));
        assertInstanceOf(Value.Number_.class, decodeOk("7"));
        assertInstanceOf(Value.Null.class, decodeOk("null"));
    }

    @Test
    public void keysAreOrdinaryData() {
        Value.Object_ object = (Value.Object_) decodeOk("{\"@type\":\"x\",\"@items\":[1]}");
        assertEquals(2, object.value.size());
        assertEquals("@type", object.value.get(0).first);
        assertEquals("@items", object.value.get(1).first);
    }

    @Test
    public void malformedInputIsLeft() {
        for (String text : new String[]{"", "{bad", "[1,]", "{\"a\":1} x", "\"unterminated", "[1e]", "01", "-", "NaN", "[1] // c", "\u0661"}) {
            assertTrue(JsonSerde.decode(text).isLeft(), "expected failure for " + text);
        }
    }

    @Test
    public void deepNestingIsLeftNotAnError() {
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < 100000; i++) {
            sb.append('[');
        }
        assertTrue(JsonSerde.decode(sb.toString()).isLeft());
    }
}
