#!/usr/bin/env python3
"""
Cross-platform Apple Dictionary (.dictionary) compiler in pure Python (stdlib only).

Replaces Apple's Dictionary Development Kit (build_dict.sh + x86_64 CoreServices
wrappers + Perl scripts) so .dictionary bundles can be built on Linux, macOS, or
Windows with zero external dependencies.

Generates IDXDictionaryVersion 1 (macOS 10.5+ compatible, natively supported on
modern macOS including macOS 15 Sequoia):
  - Contents/Info.plist       (binary plist with IDXDictionaryIndexes schema)
  - Contents/DefaultStyle.css
  - Contents/Body.data        (HeapAccessMethod, zlib-compressed XML entries)
  - Contents/KeyText.data     (HeapAccessMethod, uncompressed UTF-16LE key records)
  - Contents/KeyText.index    (TrieAccessMethod 'eirt' double-array trie)
  - Contents/EntryID.data     (HeapAccessMethod, uncompressed reference records)
  - Contents/EntryID.index    (TrieAccessMethod 'eirt' double-array trie)

Designed to serve both as a working production builder and as a clean reference
specification for a future Zig port.
"""

from __future__ import annotations

import argparse
from array import array
import html
import os
from pathlib import Path
import plistlib
import re
import shutil
import struct
import sys
import time
import unicodedata
import zlib


# =============================================================================
# 1. Key normalization (clean-room match for DCSNormalizeSearchString &
#    add_supplementary_key)
# =============================================================================

# Characters replaced during search-key normalization (matches DCSNormalizeSearchString).
_NORM_TRANS = str.maketrans({
    "\u00ad": "",    # SOFT HYPHEN -> removed
    "-": " ",        # HYPHEN-MINUS -> space
    "\u2010": " ",   # HYPHEN -> space
    "\u2013": " ",   # EN DASH -> space
    "\u2014": " ",   # EM DASH -> space
    "\u2015": " ",   # HORIZONTAL BAR -> space
    "\u2212": " ",   # MINUS SIGN -> space
    "\uff0d": " ",   # FULLWIDTH HYPHEN-MINUS -> space
    "\u00a0": " ",   # NO-BREAK SPACE -> space
    "\u3000": " ",   # IDEOGRAPHIC SPACE -> space
    "\u2000": "\u2002",  # EN QUAD -> EN SPACE
    "\u2001": "\u2003",  # EM QUAD -> EM SPACE
    "\u2018": "'",   # LEFT SINGLE QUOTATION MARK
    "\u2019": "'",   # RIGHT SINGLE QUOTATION MARK
    "\uff07": "'",   # FULLWIDTH APOSTROPHE
    "\u201c": '"',   # LEFT DOUBLE QUOTATION MARK
    "\u201d": '"',   # RIGHT DOUBLE QUOTATION MARK
    "\uff02": '"',   # FULLWIDTH QUOTATION MARK
    # Common typographic ligatures / fractions expanded by DCSNormalizeSearchString
    "\ufb00": "ff",
    "\ufb01": "fi",
    "\ufb02": "fl",
    "\ufb03": "ffi",
    "\ufb04": "ffl",
    "\u00bd": "1/2",
    "\u00bc": "1/4",
    "\u00be": "3/4",
})

# Special non-decomposing Latin characters expanded by add_supplementary_key.
_SUPP_TRANS = str.maketrans({
    "\u00e6": "ae",  # æ
    "\u0153": "oe",  # œ
    "\u00df": "ss",  # ß
    "\u00f8": "o",   # ø
})


def normalize_key_text(text: str) -> str:
    """Normalize a dictionary search key the same way as DCSNormalizeSearchString."""
    s = unicodedata.normalize("NFC", text)
    s = s.translate(_NORM_TRANS)
    s = s.lower()
    return s.strip(" ")


def supplementary_key_text(normalized: str) -> str:
    """Strip diacritics and expand Latin ligatures (matches add_supplementary_key)."""
    stripped = "".join(
        ch for ch in unicodedata.normalize("NFD", normalized)
        if unicodedata.category(ch) != "Mn"
    )
    return unicodedata.normalize("NFC", stripped).translate(_SUPP_TRANS)


# =============================================================================
# 2. HeapAccessMethod writer (Body.data, KeyText.data, EntryID.data)
# =============================================================================
#
# Binary layout:
#   0x00..0x40 : 64 zero bytes
#   0x40..0x60 : 8 x uint32 LE header:
#                  [0] end_offset (bytes from 0x40 to end of last record; 32 if empty)
#                  [1] 0
#                  [2] 0xFFFFFFFF (free list head = none)
#                  [3] checkpoint_offset (offset from 0x40; 32 works for all sizes)
#                  [4] 0
#                  [5] records_since_checkpoint (total record count when checkpoint=32)
#                  [6] 0xFFFFFFFF
#                  [7] 0xFFFFFFFF
#   0x60..     : sequential records, each:
#                  uint32 LE rec_total   (= 4 + len(payload))
#                  uint32 LE payload_len (= len(payload))
#                  bytes     payload
#                Each record's "data ID" (external body ID / trie leaf offset) is
#                its byte offset relative to 0x40 (so the first record has ID 32).
#
# For compressed Body.data (HeapDataCompressionType = 1):
#   payload = uint32 LE uncompressed_len + zlib.compress(raw_utf8_xml, level=9)
#
# For uncompressed KeyText.data / EntryID.data:
#   payload = uint32 LE num_items + concat(uint16 LE len(item) + item for item in items)

class HeapWriter:
    """Writes a macOS DictionaryServices HeapAccessMethod file."""

    HEADER_PREFIX_SIZE = 0x40
    HEADER_SIZE = 0x20
    FIRST_RECORD_OFFSET = 0x20  # relative to 0x40 (i.e. absolute offset 0x60)

    def __init__(self, path: Path) -> None:
        self.path = path
        self._buf = bytearray(self.HEADER_PREFIX_SIZE + self.HEADER_SIZE)
        self._rel_offset = self.FIRST_RECORD_OFFSET
        self._record_count = 0

    def add_record(self, payload: bytes) -> int:
        """Append a record and return its data ID (offset relative to 0x40)."""
        data_id = self._rel_offset
        payload_len = len(payload)
        rec_total = payload_len + 4
        self._buf.extend(struct.pack("<II", rec_total, payload_len))
        self._buf.extend(payload)
        self._rel_offset += 4 + rec_total
        self._record_count += 1
        return data_id

    def add_compressed_body(self, xml_bytes: bytes, compress_level: int = 9) -> int:
        """Append a zlib-compressed Body.data record and return its body_id."""
        compressed = zlib.compress(xml_bytes, level=compress_level)
        payload = struct.pack("<I", len(xml_bytes)) + compressed
        return self.add_record(payload)

    def finish(self) -> int:
        """Write header and flush to disk. Returns total file size."""
        struct.pack_into(
            "<8I",
            self._buf,
            self.HEADER_PREFIX_SIZE,
            self._rel_offset,       # [0] end_offset relative to 0x40
            0,                      # [1]
            0xFFFFFFFF,             # [2]
            self.FIRST_RECORD_OFFSET,  # [3] checkpoint offset
            0,                      # [4]
            self._record_count,     # [5] record count from checkpoint
            0xFFFFFFFF,             # [6]
            0xFFFFFFFF,             # [7]
        )
        # Pad payload area after 0x40 to a 4096-byte page boundary with zeros.
        body_len = len(self._buf) - self.HEADER_PREFIX_SIZE
        rem = body_len % 4096
        if rem:
            self._buf.extend(b"\x00" * (4096 - rem))
        self.path.write_bytes(self._buf)
        return len(self._buf)


# =============================================================================
# 3. TrieAccessMethod writer ('eirt' Double-Array Trie: KeyText.index, EntryID.index)
# =============================================================================
#
# Binary layout:
#   0x00..0x40 : 64 zero bytes
#   0x40..0x50 : 16-byte header:
#                  0x40: 4s     b"eirt" (little-endian 'trie')
#                  0x44: uint32 16      (header size / array offset from 0x40)
#                  0x48: uint32 0x00010101 (flags/version)
#                  0x4C: uint32 max_state  (highest used node index)
#   0x50..     : array of (int32 base, int32 check) slots:
#                  slot 0: (0, 0) unused
#                  slot 1: (base=1, check=0) root state
#                  transition on byte b (0..255) of UTF-16LE key:
#                    c = b + 1 (1..256)
#                    t = base[s] + c
#                    valid iff check[t] == s
#                  terminator (end of key):
#                    c = 0
#                    leaf = base[s]
#                    valid iff check[leaf] == s
#                    base[leaf] = -data_id (negative offset into *.data relative to 0x40)
#   Tail       : zero-padded so at least max(max_state + 1, max_base + 257) slots exist,
#                and (file_size - 0x40) is a multiple of 4096 bytes.

class DoubleArrayTrieBuilder:
    """Fast DARTS-style Double-Array Trie builder matching Apple's 'eirt' format."""

    MAGIC = b"eirt"
    HEADER_PREFIX_SIZE = 0x40
    HEADER_SIZE = 16
    FLAGS = 0x00010101

    def __init__(self) -> None:
        # Interleaved int32 array: nodes[2*i] = base[i], nodes[2*i + 1] = check[i]
        init_cap = 1024
        self._nodes = array("i", [0]) * (2 * init_cap)
        self._used = bytearray(init_cap)
        self._cap = init_cap
        # Reserve slot 0 (unused) and slot 1 (root: base=1, check=0)
        self._used[0] = 1
        self._used[1] = 1
        self._nodes[2] = 1  # base[1] = 1
        self._nodes[3] = 0  # check[1] = 0
        self._max_state = 1
        self._max_base = 1
        self._next_check_pos = 2

    def _ensure_capacity(self, min_index: int) -> None:
        if min_index < self._cap:
            return
        new_cap = self._cap
        while new_cap <= min_index:
            new_cap *= 2
        grow = new_cap - self._cap
        self._nodes.extend(array("i", [0]) * (2 * grow))
        self._used.extend(b"\x00" * grow)
        self._cap = new_cap

    def _find_base(self, child_codes: list[int]) -> int:
        """Find smallest base >= 1 such that all base + c are >= 2 and unused."""
        first_c = child_codes[0]
        last_c = child_codes[-1]
        used = self._used

        # Start scanning pos = base + first_c.
        # Need base >= 1 => pos >= first_c + 1, and pos >= 2.
        min_pos = first_c + 1 if first_c >= 1 else 2
        pos = self._next_check_pos if self._next_check_pos > min_pos else min_pos
        first_probe = pos
        nonzero_num = 0
        n_children = len(child_codes)

        while True:
            # Fast C-level jump to the next free slot for first_c
            self._ensure_capacity(pos + (last_c - first_c) + 1)
            used = self._used
            if used[pos]:
                nxt = used.find(0, pos + 1)
                if nxt == -1:
                    nxt = self._cap
                nonzero_num += nxt - pos
                pos = nxt
                self._ensure_capacity(pos + (last_c - first_c) + 1)
                used = self._used

            base = pos - first_c
            if n_children == 1:
                break

            # Verify all remaining child slots are free
            ok = True
            for i in range(1, n_children):
                if used[base + child_codes[i]]:
                    ok = False
                    break
            if ok:
                break

            nonzero_num += 1
            pos += 1

        # DARTS heuristic: advance next_check_pos when density exceeds 95%
        span = pos - self._next_check_pos + 1
        if span > 0 and nonzero_num * 100 >= 95 * span:
            self._next_check_pos = pos

        return base

    def build(self, sorted_items: list[tuple[bytes, int]]) -> None:
        """
        Build the trie from (key_utf16le_bytes, data_id) pairs.
        `sorted_items` MUST be strictly sorted by `key_utf16le_bytes` with unique keys.
        """
        if not sorted_items:
            return

        keys = [k for k, _ in sorted_items]
        vals = [v for _, v in sorted_items]

        # Iterative DFS stack: (parent_state, depth, lo, hi, is_root)
        stack: list[tuple[int, int, int, int, bool]] = [(1, 0, 0, len(keys), True)]

        while stack:
            parent, depth, lo, hi, is_root = stack.pop()

            child_codes: list[int] = []
            # Each entry: (code, sub_lo, sub_hi, leaf_val_or_None)
            children: list[tuple[int, int, int, int | None]] = []

            i = lo
            if len(keys[i]) == depth:
                child_codes.append(0)
                children.append((0, i, i + 1, vals[i]))
                i += 1

            while i < hi:
                b = keys[i][depth]
                j = i + 1
                while j < hi and keys[j][depth] == b:
                    j += 1
                code = b + 1
                child_codes.append(code)
                children.append((code, i, j, None))
                i = j

            if is_root:
                # Apple's root always has base[1] = 1 (slots 2..257 for first byte).
                # (Valid whenever there is no empty key "", which has code 0 -> slot 1.)
                if child_codes[0] == 0:
                    base = self._find_base(child_codes)
                else:
                    base = 1
                    self._ensure_capacity(base + child_codes[-1] + 1)
            else:
                base = self._find_base(child_codes)

            nodes = self._nodes
            used = self._used
            nodes[2 * parent] = base
            if base > self._max_base:
                self._max_base = base

            # Reserve all child slots first so descendants cannot overwrite siblings
            to_push: list[tuple[int, int, int, int, bool]] = []
            for code, sub_lo, sub_hi, leaf_val in children:
                slot = base + code
                used[slot] = 1
                nodes[2 * slot + 1] = parent  # check[slot] = parent
                if slot > self._max_state:
                    self._max_state = slot
                if leaf_val is not None:
                    nodes[2 * slot] = -leaf_val  # base[leaf] = -data_id
                else:
                    to_push.append((slot, depth + 1, sub_lo, sub_hi, False))

            # Push in reverse so DFS visits children in ascending byte order
            for item in reversed(to_push):
                stack.append(item)

    def write(self, path: Path) -> tuple[int, int]:
        """Write the 'eirt' file to `path`. Returns (file_size, max_state)."""
        # Guarantee zero-filled slack beyond max_base + 256 so prefix/wildcard scans
        # can never read past EOF, then round (file_size - 0x40) up to 4096 bytes.
        min_slots = max(self._max_state + 1, self._max_base + 257)
        raw_body = self.HEADER_SIZE + min_slots * 8
        padded_body = ((raw_body + 4095) // 4096) * 4096
        total_slots = (padded_body - self.HEADER_SIZE) // 8

        self._ensure_capacity(total_slots)
        header = (
            b"\x00" * self.HEADER_PREFIX_SIZE
            + struct.pack("<4sIII", self.MAGIC, self.HEADER_SIZE, self.FLAGS, self._max_state)
        )
        # Ensure little-endian byte order on big-endian hosts too
        out_arr = self._nodes[: 2 * total_slots]
        if sys.byteorder != "little":
            out_arr = array("i", out_arr)
            out_arr.byteswap()

        with open(path, "wb") as f:
            f.write(header)
            f.write(out_arr.tobytes())

        return self.HEADER_PREFIX_SIZE + padded_body, self._max_state


# =============================================================================
# 4. XML parsing & extraction (matches make_line.pl, make_body.pl,
#    extract_index.pl, extract_referred_id.pl, remove_duplicate_key.pl)
# =============================================================================

_LOCALIZED_INDEX_RE = re.compile(
    r"<d:index>[ \t\n]*<d:index_value>([^<]*)</d:index_value>[ \t\n]*"
    r"<d:index_title>([^<]*)</d:index_title>[ \t\n]*</d:index>"
)
_ENTRY_RE = re.compile(r"(<d:entry\b[^>]*>)(.*?)(</d:entry>)", re.DOTALL)
_INDEX_TAG_RE = re.compile(r"<d:index\s+[^<]+/>|<d:index\s+[^<]+>[ \t\n]*</d:index>")
_BLANK_LINE_RE = re.compile(r"\n[ \t]*\n")
_A_TAG_RE = re.compile(r"<a\s+([^>]+)>", re.DOTALL)

_ATTR_ID_RE = re.compile(r"""(?:^|\s)id\s*=\s*("([^"]+)"|'([^']+)')""")
_ATTR_HREF_RE = re.compile(r"""(?:^|\s)href\s*=\s*("([^"]+)"|'([^']+)')""")
_ATTR_D_TITLE_RE = re.compile(r"""(?:^|\s)d:title\s*=\s*("([^"]*)"|'([^']*)')""")
_ATTR_D_VALUE_RE = re.compile(r"""(?:^|\s)d:value\s*=\s*("([^"]+)"|'([^']+)')""")
_ATTR_D_PARENTAL_RE = re.compile(r"""(?:^|\s)d:parental-control\s*=\s*("([^"]+)"|'([^']+)')""")
_ATTR_D_PRIORITY_RE = re.compile(r"""(?:^|\s)d:priority\s*=\s*("([^"]+)"|'([^']+)')""")
_ATTR_D_ANCHOR_RE = re.compile(r"""(?:^|\s)d:anchor\s*=\s*("([^"]+)"|'([^']+)')""")
_ATTR_D_YOMI_RE = re.compile(r"""(?:^|\s)d:yomi\s*=\s*("([^"]+)"|'([^']+)')""")

_XDICT_REF_RE = re.compile(r"^\s*x-dictionary:r:(.+?)\s*$")
_D_NS_DECL = ' xmlns:d="http://www.apple.com/DTDs/DictionaryService-1.0.rng"'

_PRIORITY_MAX = 9
_PRIORITY_SHIFT = 1


def _attr(regex: re.Pattern[str], tag: str) -> str | None:
    m = regex.search(tag)
    if not m:
        return None
    return m.group(2) if m.group(2) is not None else m.group(3)


def _decode_xml_entities(s: str) -> str:
    return html.unescape(s) if "&" in s else s


def encode_key_record(
    body_id: int,
    flags: int,
    keyword: str,
    headword: str,
    entry_title: str,
    anchor: str,
    yomi: str,
) -> bytes:
    """
    Encode one DCSKeywordIndex record item matching Info.plist schema:
      DCSExternalBodyID : uint32 LE (4 bytes)
      DCSPrivateFlag    : uint16 LE (2 bytes)
      DCSKeyword        : uint16 LE byte_len + UTF-16LE bytes
      DCSHeadword       : uint16 LE byte_len + UTF-16LE bytes
      DCSEntryTitle     : uint16 LE byte_len + UTF-16LE bytes
      DCSAnchor         : uint16 LE byte_len + UTF-16LE bytes
      DCSYomiWord       : uint16 LE byte_len + UTF-16LE bytes
    """
    kw_b = keyword.encode("utf-16-le")
    hw_b = headword.encode("utf-16-le")
    et_b = entry_title.encode("utf-16-le")
    an_b = anchor.encode("utf-16-le")
    yo_b = yomi.encode("utf-16-le")
    return b"".join((
        struct.pack("<IH", body_id, flags),
        struct.pack("<H", len(kw_b)), kw_b,
        struct.pack("<H", len(hw_b)), hw_b,
        struct.pack("<H", len(et_b)), et_b,
        struct.pack("<H", len(an_b)), an_b,
        struct.pack("<H", len(yo_b)), yo_b,
    ))


def pack_heap_items(items: list[bytes]) -> bytes:
    """Pack a list of variable-length items into a HeapAccessMethod record payload."""
    parts = [struct.pack("<I", len(items))]
    for item in items:
        parts.append(struct.pack("<H", len(item)))
        parts.append(item)
    return b"".join(parts)


# =============================================================================
# 5. Info.plist template (IDXDictionaryVersion = 1, read-only)
# =============================================================================

def build_info_plist(source_plist: dict) -> dict:
    """Merge user plist properties with Apple's IDXDictionaryIndexes schema."""
    plist = dict(source_plist)
    plist.setdefault("CFBundleInfoDictionaryVersion", "6.0")
    plist["DCSBuildToolVersion"] = 3
    plist["DCSDictionaryCSS"] = "DefaultStyle.css"
    plist["IDXDictionaryVersion"] = 1
    plist["IDXDictionaryIndexes"] = [
        {
            "IDXIndexAccessMethod": "com.apple.TrieAccessMethod",
            "IDXIndexBigEndian": False,
            "IDXIndexDataFields": {
                "IDXExternalDataFields": [
                    {
                        "IDXDataFieldName": "DCSExternalBodyID",
                        "IDXDataSize": 4,
                        "IDXIndexName": "DCSBodyDataIndex",
                    }
                ],
                "IDXFixedDataFields": [
                    {
                        "IDXDataFieldName": "DCSPrivateFlag",
                        "IDXDataSize": 2,
                    }
                ],
                "IDXVariableDataFields": [
                    {"IDXDataFieldName": "DCSKeyword", "IDXDataSizeLength": 2},
                    {"IDXDataFieldName": "DCSHeadword", "IDXDataSizeLength": 2},
                    {"IDXDataFieldName": "DCSEntryTitle", "IDXDataSizeLength": 2},
                    {"IDXDataFieldName": "DCSAnchor", "IDXDataSizeLength": 2},
                    {"IDXDataFieldName": "DCSYomiWord", "IDXDataSizeLength": 2},
                ],
            },
            "IDXIndexDataSizeLength": 2,
            "IDXIndexKeyMatchingMethods": [
                "IDXExactMatch",
                "IDXPrefixMatch",
                "IDXCommonPrefixMatch",
                "IDXWildcardMatch",
                "IDXAllMatch",
            ],
            "IDXIndexName": "DCSKeywordIndex",
            "IDXIndexPath": "KeyText.index",
            "IDXIndexSupportDataID": False,
            "IDXIndexWritable": False,
            "TrieAuxiliaryDataOptions": {
                "IDXIndexPath": "KeyText.data",
            },
        },
        {
            "IDXIndexAccessMethod": "com.apple.TrieAccessMethod",
            "IDXIndexBigEndian": False,
            "IDXIndexDataFields": {
                "IDXExternalDataFields": [
                    {
                        "IDXDataFieldName": "DCSExternalBodyID",
                        "IDXDataSize": 4,
                        "IDXIndexName": "DCSBodyDataIndex",
                    }
                ],
            },
            "IDXIndexDataSizeLength": 2,
            "IDXIndexKeyMatchingMethods": [
                "IDXExactMatch",
            ],
            "IDXIndexName": "DCSReferenceIndex",
            "IDXIndexPath": "EntryID.index",
            "IDXIndexSupportDataID": False,
            "IDXIndexWritable": False,
            "TrieAuxiliaryDataOptions": {
                "IDXIndexPath": "EntryID.data",
            },
        },
        {
            "HeapDataCompressionType": 1,
            "IDXIndexAccessMethod": "com.apple.HeapAccessMethod",
            "IDXIndexBigEndian": False,
            "IDXIndexDataFields": {
                "IDXVariableDataFields": [
                    {"IDXDataFieldName": "DCSBodyData", "IDXDataSizeLength": 4},
                ],
            },
            "IDXIndexName": "DCSBodyDataIndex",
            "IDXIndexPath": "Body.data",
            "IDXIndexSupportDataID": True,
            "IDXIndexWritable": False,
        },
    ]
    return plist


# =============================================================================
# 6. End-to-end dictionary compiler
# =============================================================================

def compile_dictionary(
    dict_name: str,
    xml_path: Path,
    css_path: Path,
    plist_path: Path,
    output_dir: Path,
    other_resources_dir: Path | None = None,
    add_supplementary_keys: bool = True,
    preserve_unused_ref_ids: bool = False,
    compress_level: int = 9,
) -> Path:
    t0 = time.perf_counter()

    # Load user plist
    with open(plist_path, "rb") as f:
        user_plist = plistlib.load(f)

    front_matter_id = user_plist.get("DCSDictionaryFrontMatterReferenceID")

    # Prepare bundle directory
    bundle_path = output_dir / f"{dict_name}.dictionary"
    contents_dir = bundle_path / "Contents"
    if bundle_path.exists():
        shutil.rmtree(bundle_path)
    contents_dir.mkdir(parents=True, exist_ok=True)

    # Read and preprocess XML source
    print(f"- Reading {xml_path}")
    raw_xml = xml_path.read_text(encoding="utf-8").replace("\r", "\n")
    if "<d:index_value>" in raw_xml:
        raw_xml = _LOCALIZED_INDEX_RE.sub(
            r'<d:index d:value="\1" d:title="\2"/>', raw_xml
        )

    # Stream entries into Body.data while collecting key index & reference IDs
    body_writer = HeapWriter(contents_dir / "Body.data")

    # key_utf16le_bytes -> list of encoded key record bytes
    key_records: dict[bytes, list[bytes]] = {}
    # entry_id -> body_id (in document order)
    entry_body_map: list[tuple[str, int]] = []
    referred_ids: set[str] = set()
    if front_matter_id:
        referred_ids.add(front_matter_id)

    entry_count = 0
    total_index_records = 0

    print("- Building Body.data and extracting indexes")
    for m in _ENTRY_RE.finditer(raw_xml):
        open_tag, inner, close_tag = m.group(1), m.group(2), m.group(3)
        entry_id = _attr(_ATTR_ID_RE, open_tag)
        if not entry_id:
            raise ValueError(f"Entry missing id attribute: {open_tag[:120]}")

        # Prepare body XML: add xmlns:d on <d:entry>, strip <d:index>, collapse double blank lines
        if "xmlns:d=" not in open_tag:
            body_open = "<d:entry" + _D_NS_DECL + open_tag[len("<d:entry"):]
        else:
            body_open = open_tag
        body_inner = _INDEX_TAG_RE.sub("", inner)
        body_xml = _BLANK_LINE_RE.sub("\n", body_open + body_inner + close_tag + "\n")
        body_id = body_writer.add_compressed_body(
            body_xml.encode("utf-8"), compress_level=compress_level
        )
        entry_body_map.append((entry_id, body_id))
        entry_count += 1

        # Extract x-dictionary:r: references
        if "x-dictionary:r:" in inner:
            for am in _A_TAG_RE.finditer(inner):
                href = _attr(_ATTR_HREF_RE, am.group(1))
                if not href:
                    continue
                rm = _XDICT_REF_RE.match(href)
                if not rm:
                    continue
                ref_id = rm.group(1)
                if ":" in ref_id:
                    ref_id = ref_id.split(":", 1)[0]
                if ref_id:
                    referred_ids.add(_decode_xml_entities(ref_id))

        # Entry-level attributes for <d:index>
        entry_parental = int(_attr(_ATTR_D_PARENTAL_RE, open_tag) or "0")
        raw_etitle = _attr(_ATTR_D_TITLE_RE, open_tag)
        entry_title = _decode_xml_entities(raw_etitle) if raw_etitle else ""
        entry_yomi = _attr(_ATTR_D_YOMI_RE, open_tag)

        # Deduplicate identical index rows within the same entry (matches remove_duplicate_key.pl)
        seen_in_entry: set[tuple[str, int, str, str, str, str]] = set()

        for im in _INDEX_TAG_RE.finditer(inner):
            idx_tag = im.group(0)
            raw_val = _attr(_ATTR_D_VALUE_RE, idx_tag)
            if raw_val is None:
                continue
            raw_title = _attr(_ATTR_D_TITLE_RE, idx_tag)
            if raw_title is None:
                raw_title = raw_val

            val = _decode_xml_entities(raw_val)
            title = _decode_xml_entities(raw_title)

            idx_parental = int(_attr(_ATTR_D_PARENTAL_RE, idx_tag) or "0")
            flags = idx_parental if idx_parental > 0 else entry_parental

            idx_prio_str = _attr(_ATTR_D_PRIORITY_RE, idx_tag)
            if idx_prio_str:
                idx_prio = int(idx_prio_str)
                if 0 < idx_prio <= _PRIORITY_MAX:
                    flags |= idx_prio << _PRIORITY_SHIFT

            anchor = _attr(_ATTR_D_ANCHOR_RE, idx_tag) or ""
            yomi_raw = _attr(_ATTR_D_YOMI_RE, idx_tag)
            if yomi_raw is None:
                yomi_raw = entry_yomi or ""
            yomi = _decode_xml_entities(yomi_raw)

            et = "" if entry_title == title else entry_title

            norm = normalize_key_text(val)
            if not norm:
                continue

            candidates = [norm]
            if add_supplementary_keys:
                supp = supplementary_key_text(norm)
                if supp and supp != norm:
                    candidates.append(supp)

            for kw in candidates:
                dedup_tuple = (kw, flags, title, anchor, yomi, et)
                if dedup_tuple in seen_in_entry:
                    continue
                seen_in_entry.add(dedup_tuple)
                rec_bytes = encode_key_record(body_id, flags, kw, title, et, anchor, yomi)
                kw_bytes = kw.encode("utf-16-le")
                key_records.setdefault(kw_bytes, []).append(rec_bytes)
                total_index_records += 1

    body_size = body_writer.finish()
    t1 = time.perf_counter()
    print(f"  Body.data: {entry_count:,} entries, {body_size:,} bytes ({t1 - t0:.2f}s)")

    # Build KeyText.data and KeyText.index (sorted by UTF-16LE bytes!)
    print(f"- Building KeyText.data & KeyText.index ({len(key_records):,} unique keys, {total_index_records:,} records)")
    kt_writer = HeapWriter(contents_dir / "KeyText.data")
    kt_trie_items: list[tuple[bytes, int]] = []
    for kw_bytes in sorted(key_records.keys()):
        payload = pack_heap_items(key_records[kw_bytes])
        data_id = kt_writer.add_record(payload)
        kt_trie_items.append((kw_bytes, data_id))
    kt_data_size = kt_writer.finish()

    kt_trie = DoubleArrayTrieBuilder()
    kt_trie.build(kt_trie_items)
    kt_idx_size, kt_max_state = kt_trie.write(contents_dir / "KeyText.index")
    t2 = time.perf_counter()
    print(
        f"  KeyText.data: {kt_data_size:,} bytes | "
        f"KeyText.index: {kt_idx_size:,} bytes (max_state={kt_max_state:,}) ({t2 - t1:.2f}s)"
    )

    # Build EntryID.data and EntryID.index
    ref_records: dict[bytes, list[bytes]] = {}
    for eid, bid in entry_body_map:
        if preserve_unused_ref_ids or eid in referred_ids:
            ref_records.setdefault(eid.encode("utf-16-le"), []).append(struct.pack("<I", bid))

    print(f"- Building EntryID.data & EntryID.index ({len(ref_records):,} reference IDs)")
    eid_writer = HeapWriter(contents_dir / "EntryID.data")
    eid_trie_items: list[tuple[bytes, int]] = []
    for eid_bytes in sorted(ref_records.keys()):
        payload = pack_heap_items(ref_records[eid_bytes])
        data_id = eid_writer.add_record(payload)
        eid_trie_items.append((eid_bytes, data_id))
    eid_data_size = eid_writer.finish()

    eid_trie = DoubleArrayTrieBuilder()
    eid_trie.build(eid_trie_items)
    eid_idx_size, eid_max_state = eid_trie.write(contents_dir / "EntryID.index")
    print(
        f"  EntryID.data: {eid_data_size:,} bytes | "
        f"EntryID.index: {eid_idx_size:,} bytes (max_state={eid_max_state:,})"
    )

    # Write binary Info.plist
    info_plist = build_info_plist(user_plist)
    with open(contents_dir / "Info.plist", "wb") as f:
        plistlib.dump(info_plist, f, fmt=plistlib.FMT_BINARY)

    # Copy CSS and optional OtherResources
    shutil.copyfile(css_path, contents_dir / "DefaultStyle.css")
    if other_resources_dir and other_resources_dir.is_dir():
        for item in other_resources_dir.iterdir():
            dest = contents_dir / item.name
            if item.is_dir():
                shutil.copytree(item, dest, symlinks=True, dirs_exist_ok=True)
            else:
                shutil.copy2(item, dest)

    t3 = time.perf_counter()
    print(f"- Finished building {bundle_path} in {t3 - t0:.2f}s")
    return bundle_path


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Build an Apple .dictionary bundle without Apple's Dictionary Development Kit."
    )
    parser.add_argument("dict_name", help="Dictionary bundle name (without .dictionary)")
    parser.add_argument("src_xml", type=Path, help="Path to Apple Dictionary XML source")
    parser.add_argument("css_path", type=Path, help="Path to DefaultStyle.css")
    parser.add_argument("plist_path", type=Path, help="Path to source Info.plist")
    parser.add_argument(
        "-o", "--output-dir",
        type=Path,
        default=Path("objects"),
        help="Output directory for <dict_name>.dictionary (default: objects)",
    )
    parser.add_argument(
        "--other-resources",
        type=Path,
        default=None,
        help="Optional directory of extra resources to copy into Contents/",
    )
    parser.add_argument(
        "--no-supplementary-keys",
        action="store_true",
        help="Disable diacritic-stripped / ligature-expanded supplementary keys",
    )
    parser.add_argument(
        "--preserve-unused-ref-ids",
        action="store_true",
        help="Index all entry IDs in EntryID.index instead of only referenced ones",
    )
    parser.add_argument(
        "--compress-level",
        type=int,
        default=9,
        choices=range(1, 10),
        help="zlib compression level for Body.data (default: 9)",
    )

    args = parser.parse_args(argv)
    compile_dictionary(
        dict_name=args.dict_name,
        xml_path=args.src_xml,
        css_path=args.css_path,
        plist_path=args.plist_path,
        output_dir=args.output_dir,
        other_resources_dir=args.other_resources,
        add_supplementary_keys=not args.no_supplementary_keys,
        preserve_unused_ref_ids=args.preserve_unused_ref_ids,
        compress_level=args.compress_level,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
