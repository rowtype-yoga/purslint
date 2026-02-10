"use strict";
Object.defineProperty(exports, "__esModule", { value: true });
const bun_test_1 = require("bun:test");
const signatureHelpCache_1 = require("./signatureHelpCache");
const sig = {
    signatures: [{ label: "span :: Record props -> JSX" }],
    activeSignature: 0,
    activeParameter: 0,
};
const sig2 = {
    signatures: [{ label: "handler :: Event -> Effect Unit" }],
    activeSignature: 0,
    activeParameter: 0,
};
const uri = "file:///test.purs";
(0, bun_test_1.describe)("SignatureHelpCache", () => {
    (0, bun_test_1.test)("returns server result when present", () => {
        const cache = (0, signatureHelpCache_1.createSignatureHelpCache)();
        (0, bun_test_1.expect)(cache.process(sig, false, uri)).toBe(sig);
    });
    (0, bun_test_1.test)("caches and returns on retrigger with null", () => {
        const cache = (0, signatureHelpCache_1.createSignatureHelpCache)();
        cache.process(sig, false, uri);
        (0, bun_test_1.expect)(cache.process(null, true, uri)).toBe(sig);
    });
    (0, bun_test_1.test)("returns undefined on new trigger with null", () => {
        const cache = (0, signatureHelpCache_1.createSignatureHelpCache)();
        cache.process(sig, false, uri);
        (0, bun_test_1.expect)(cache.process(null, false, uri)).toBeUndefined();
    });
    (0, bun_test_1.test)("clears cache after new trigger with null", () => {
        const cache = (0, signatureHelpCache_1.createSignatureHelpCache)();
        cache.process(sig, false, uri);
        cache.process(null, false, uri);
        (0, bun_test_1.expect)(cache.process(null, true, uri)).toBeUndefined();
    });
    (0, bun_test_1.test)("does not return cache for different uri", () => {
        const cache = (0, signatureHelpCache_1.createSignatureHelpCache)();
        cache.process(sig, false, uri);
        (0, bun_test_1.expect)(cache.process(null, true, "file:///other.purs")).toBeUndefined();
    });
    (0, bun_test_1.test)("updates cache when server returns new result", () => {
        const cache = (0, signatureHelpCache_1.createSignatureHelpCache)();
        cache.process(sig, false, uri);
        cache.process(sig2, true, uri);
        (0, bun_test_1.expect)(cache.process(null, true, uri)).toBe(sig2);
    });
    (0, bun_test_1.test)("simulates full typing session: span { onClick: handler }", () => {
        const cache = (0, signatureHelpCache_1.createSignatureHelpCache)();
        // span | -> server returns span's signature (new trigger)
        (0, bun_test_1.expect)(cache.process(sig, false, uri)).toBe(sig);
        // span { | -> server returns null, FieldName (retrigger)
        (0, bun_test_1.expect)(cache.process(null, true, uri)).toBe(sig);
        // span { onClick | -> server returns null, FieldName (retrigger)
        (0, bun_test_1.expect)(cache.process(null, true, uri)).toBe(sig);
        // span { onClick: | -> server returns null, FieldValue (retrigger)
        (0, bun_test_1.expect)(cache.process(null, true, uri)).toBe(sig);
        // span { onClick: handler | -> server returns handler's sig (retrigger)
        (0, bun_test_1.expect)(cache.process(sig2, true, uri)).toBe(sig2);
        // span { onClick: handler x | -> server returns handler's sig (retrigger)
        (0, bun_test_1.expect)(cache.process(sig2, true, uri)).toBe(sig2);
        // span { onClick: handler x, | -> server returns null, FieldName (retrigger)
        (0, bun_test_1.expect)(cache.process(null, true, uri)).toBe(sig2);
    });
});
//# sourceMappingURL=signatureHelpCache.test.js.map