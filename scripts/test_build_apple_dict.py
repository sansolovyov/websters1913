#!/usr/bin/env python3
"""
Tests for scripts/build_apple_dict.py:
  1. Unit tests for key normalization, supplementary keys, HeapWriter, and DoubleArrayTrieBuilder.
  2. End-to-end synthetic dictionary round-trip test (priority, parental-control, yomi, anchor,
     localized <d:index>, x-dictionary:r: cross-references, front matter, diacritics,
     ligatures, deduplication, binary Info.plist, and compressed Body.data).
"""

from __future__ import annotations

from pathlib import Path
import plistlib
import struct
import sys
import tempfile
import unittest
import zlib

sys.path.insert(0, str(Path(__file__).resolve().parent))
import build_apple_dict as bad


def decode_bundle(bundle_dir: Path) -> dict:
    """Pure-Python decoder for an IDXDictionaryVersion 1 .dictionary bundle."""
    d = bundle_dir / "Contents"
    body = (d / "Body.data").read_bytes()

    def get_body(bid: int) -> bytes:
        pos = 0x40 + bid
        rec_total, plen = struct.unpack_from("<II", body, pos)
        assert rec_total == plen + 4
        raw = body[pos + 8 : pos + 8 + plen]
        ulen = struct.unpack_from("<I", raw, 0)[0]
        dec = zlib.decompress(raw[4:])
        assert len(dec) == ulen
        return dec

    def walk(idx_name: str, data_name: str, is_ref: bool = False) -> dict:
        idx = (d / idx_name).read_bytes()
        dat = (d / data_name).read_bytes()
        magic, hsz, flags, max_st = struct.unpack_from("<4sIII", idx, 0x40)
        assert magic == b"eirt" and hsz == 16 and flags == 0x00010101
        arr_off = 0x40 + hsz
        nodes = [struct.unpack_from("<ii", idx, arr_off + i * 8) for i in range(max_st + 1)]
        out = {}
        stack = [(1, bytearray())]
        while stack:
            s, path = stack.pop()
            b = nodes[s][0]
            if b <= 0:
                continue
            if b <= max_st and nodes[b][1] == s:
                assert nodes[b][0] < 0
                doff = -nodes[b][0]
                pos = 0x40 + doff
                rec_total, plen = struct.unpack_from("<II", dat, pos)
                assert rec_total == plen + 4
                payload = dat[pos + 8 : pos + 8 + plen]
                nrec = struct.unpack_from("<I", payload, 0)[0]
                p = 4
                recs = []
                for _ in range(nrec):
                    ilen = struct.unpack_from("<H", payload, p)[0]
                    item = payload[p + 2 : p + 2 + ilen]
                    p += 2 + ilen
                    if is_ref:
                        bid = struct.unpack_from("<I", item, 0)[0]
                        recs.append(get_body(bid))
                    else:
                        bid, fl = struct.unpack_from("<IH", item, 0)
                        q = 6
                        flds = []
                        for _ in range(5):
                            flen = struct.unpack_from("<H", item, q)[0]
                            q += 2
                            flds.append(item[q : q + flen].decode("utf-16-le"))
                            q += flen
                        assert q == len(item)
                        recs.append((get_body(bid), fl, tuple(flds)))
                assert p == len(payload)
                out[bytes(path).decode("utf-16-le")] = recs
            for byte in range(256):
                t = b + byte + 1
                if t <= max_st and nodes[t][1] == s:
                    nb = bytearray(path)
                    nb.append(byte)
                    stack.append((t, nb))
        return out

    with open(d / "Info.plist", "rb") as f:
        pl = plistlib.load(f)
    return {
        "plist": pl,
        "css": (d / "DefaultStyle.css").read_bytes(),
        "keys": walk("KeyText.index", "KeyText.data", is_ref=False),
        "refs": walk("EntryID.index", "EntryID.data", is_ref=True),
    }


class TestBuildAppleDict(unittest.TestCase):
    def test_normalization(self) -> None:
        self.assertEqual(bad.normalize_key_text("Aard-wolf"), "aard wolf")
        self.assertEqual(bad.normalize_key_text("Aaron\u2019s rod"), "aaron's rod")
        self.assertEqual(bad.normalize_key_text("-abc-"), "abc")
        self.assertEqual(bad.normalize_key_text("a--b"), "a  b")
        self.assertEqual(bad.normalize_key_text("  A\u00a0B  "), "a b")
        self.assertEqual(bad.normalize_key_text("\ufb01le"), "file")
        self.assertEqual(bad.supplementary_key_text("caf\u00e9"), "cafe")
        self.assertEqual(bad.supplementary_key_text("\u00e6sop"), "aesop")
        self.assertEqual(bad.supplementary_key_text("\u0153dipus"), "oedipus")
        self.assertEqual(bad.supplementary_key_text("stra\u00dfe"), "strasse")
        self.assertEqual(bad.supplementary_key_text("\u00f8"), "o")

    def test_empty_trie(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "empty.index"
            trie = bad.DoubleArrayTrieBuilder()
            trie.build([])
            size, max_st = trie.write(p)
            self.assertEqual(size, 64 + 4096)
            self.assertEqual(max_st, 1)

    def test_synthetic_dictionary_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td_path = Path(td)
            xml_path = td_path / "test.xml"
            css_path = td_path / "test.css"
            plist_path = td_path / "test.plist"

            xml_path.write_text(
                """<?xml version="1.0" encoding="UTF-8"?>
<d:dictionary xmlns="http://www.w3.org/1999/xhtml" xmlns:d="http://www.apple.com/DTDs/DictionaryService-1.0.rng">
<d:entry id="front_matter" d:title="Front Matter">
  <h1>Test Dict</h1>
</d:entry>
<d:entry id="e1" d:title="Caf\u00e9" d:parental-control="1" d:yomi="\u304b\u3075\u3047">
  <d:index d:value="Caf\u00e9" d:priority="2"/>
  <d:index d:value="co-operate" d:title="Co-operate" d:anchor="sec1"/>
  <d:index><d:index_value>\u00c6sop</d:index_value><d:index_title>\u00c6sop</d:index_title></d:index>
  <p>See <a href="x-dictionary:r:e2">second</a> and <a href="x-dictionary:r:e3:com.example.test">third</a>.</p>
</d:entry>
<d:entry id="e2" d:title="Second">
  <d:index d:value="second"/>
  <d:index d:value="second"/>
  <p>Body 2</p>
</d:entry>
<d:entry id="e3" d:title="Third">
  <d:index d:value="Stra\u00dfe"/>
  <p>Body 3</p>
</d:entry>
</d:dictionary>
""",
                encoding="utf-8",
            )
            css_path.write_text("body { color: black; }\n", encoding="utf-8")
            plist_path.write_text(
                """<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleDevelopmentRegion</key><string>English</string>
  <key>CFBundleIdentifier</key><string>com.example.test</string>
  <key>CFBundleName</key><string>TestDict</string>
  <key>CFBundleShortVersionString</key><string>1.0</string>
  <key>DCSDictionaryFrontMatterReferenceID</key><string>front_matter</string>
</dict>
</plist>
""",
                encoding="utf-8",
            )

            py_bundle = bad.compile_dictionary(
                dict_name="TestDict",
                xml_path=xml_path,
                css_path=css_path,
                plist_path=plist_path,
                output_dir=td_path / "out_py",
            )
            t_py = decode_bundle(py_bundle)

            self.assertEqual(t_py["plist"]["IDXDictionaryVersion"], 1)
            self.assertEqual(t_py["plist"]["CFBundleIdentifier"], "com.example.test")
            self.assertEqual(t_py["css"], b"body { color: black; }\n")
            self.assertEqual(
                sorted(t_py["keys"].keys()),
                ["aesop", "cafe", "caf\u00e9", "co operate", "second", "strasse", "stra\u00dfe", "\u00e6sop"],
            )
            self.assertEqual(sorted(t_py["refs"].keys()), ["e2", "e3", "front_matter"])

            # Check priority (2 << 1 = 4) | parental-control (1) = 5 on Café, plus yomi & empty entry_title
            body_e1, flags_cafe, fields_cafe = t_py["keys"]["caf\u00e9"][0]
            self.assertEqual(flags_cafe, 5)
            self.assertEqual(fields_cafe, ("caf\u00e9", "Caf\u00e9", "", "", "\u304b\u3075\u3047"))
            self.assertNotIn(b"<d:index", body_e1)
            self.assertIn(b'xmlns:d="http://www.apple.com/DTDs/DictionaryService-1.0.rng"', body_e1)

            # Check anchor & entry_title when index title differs from entry title
            _, flags_coop, fields_coop = t_py["keys"]["co operate"][0]
            self.assertEqual(flags_coop, 1)
            self.assertEqual(fields_coop, ("co operate", "Co-operate", "Caf\u00e9", "sec1", "\u304b\u3075\u3047"))

            # Check deduplication on "second" and reference target body
            self.assertEqual(len(t_py["keys"]["second"]), 1)
            self.assertIn(b"Body 2", t_py["refs"]["e2"][0])
            self.assertIn(b"Body 3", t_py["refs"]["e3"][0])
            self.assertIn(b"Test Dict", t_py["refs"]["front_matter"][0])


if __name__ == "__main__":
    unittest.main()
