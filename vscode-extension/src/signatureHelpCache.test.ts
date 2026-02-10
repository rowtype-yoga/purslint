import { describe, test, expect } from "bun:test";
import { createSignatureHelpCache } from "./signatureHelpCache";

type Sig = { label: string };

const sig: Sig = { label: "span :: Record props -> JSX" };
const sig2: Sig = { label: "handler :: Event -> Effect Unit" };
const uri = "file:///test.purs";

describe("SignatureHelpCache", () => {
  test("returns server result when present", () => {
    const cache = createSignatureHelpCache<Sig>();
    expect(cache.process(sig, false, uri)).toBe(sig);
  });

  test("caches and returns on retrigger with null", () => {
    const cache = createSignatureHelpCache<Sig>();
    cache.process(sig, false, uri);
    expect(cache.process(null, true, uri)).toBe(sig);
  });

  test("returns undefined on new trigger with null", () => {
    const cache = createSignatureHelpCache<Sig>();
    cache.process(sig, false, uri);
    expect(cache.process(null, false, uri)).toBeUndefined();
  });

  test("clears cache after new trigger with null", () => {
    const cache = createSignatureHelpCache<Sig>();
    cache.process(sig, false, uri);
    cache.process(null, false, uri);
    expect(cache.process(null, true, uri)).toBeUndefined();
  });

  test("does not return cache for different uri", () => {
    const cache = createSignatureHelpCache<Sig>();
    cache.process(sig, false, uri);
    expect(cache.process(null, true, "file:///other.purs")).toBeUndefined();
  });

  test("updates cache when server returns new result", () => {
    const cache = createSignatureHelpCache<Sig>();
    cache.process(sig, false, uri);
    cache.process(sig2, true, uri);
    expect(cache.process(null, true, uri)).toBe(sig2);
  });

  test("simulates full typing session: span { onClick: handler }", () => {
    const cache = createSignatureHelpCache<Sig>();

    // span | -> server returns span's signature (new trigger)
    expect(cache.process(sig, false, uri)).toBe(sig);

    // span { | -> server returns null, FieldName (retrigger)
    expect(cache.process(null, true, uri)).toBe(sig);

    // span { onClick | -> server returns null, FieldName (retrigger)
    expect(cache.process(null, true, uri)).toBe(sig);

    // span { onClick: | -> server returns null, FieldValue (retrigger)
    expect(cache.process(null, true, uri)).toBe(sig);

    // span { onClick: handler | -> server returns handler's sig (retrigger)
    expect(cache.process(sig2, true, uri)).toBe(sig2);

    // span { onClick: handler x | -> server returns handler's sig (retrigger)
    expect(cache.process(sig2, true, uri)).toBe(sig2);

    // span { onClick: handler x, | -> server returns null, FieldName (retrigger)
    expect(cache.process(null, true, uri)).toBe(sig2);
  });
});
