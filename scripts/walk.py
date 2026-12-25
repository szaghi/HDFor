#!/usr/bin/env python3
"""Walk an HDF5 file with Python alone and list the structures it is made of.

Usage: python3 scripts/walk.py [--contract PAGE [--written]] [--blocks] FILE...

It follows the file from its superblock to every object header, message, B-tree node, heap block and chunk index, as the
HDF5 File Format Specification 3.0 describes them, with no HDF5 library: what it says of a file is independent of the
library and of HDFor. Each structure is counted under a key, such as `superblock 2` or `layout 3 contiguous`, and every
checksum is verified.

With --contract, each key met must be in the first column of a table of PAGE (docs/guide/contract.md), in backticks:
the file holds nothing HDFor has not decided how to treat. With --written too, each key met must also be one that the
column Written of its row does not deny (it does not start with "no"): for the files HDFor writes, the column is then a
claim checked, not a note. With --blocks it lists the checksummed blocks of the file:
address, bytes covered, where in them the checksum is taken as zero (-1: it follows them), checksum, name. With --map it
lists them with the data, in the order of the file: address, bytes, `meta` or `data`, and the name of the block, or of a
link to the dataset whose data it is (contiguous data, and chunks listed by a version 1 B-tree, one chunk or a fixed
array; those of other indexes are not listed).

Exit status 1 for a checksum that fails, a structure it cannot follow, or a key that is not in the contract (or, with
--written, one the contract says HDFor does not write).
"""

from __future__ import annotations

import argparse
import re
import sys
from collections import Counter
from pathlib import Path

SIGNATURE = b"\x89HDF\r\n\x1a\n"
MASK = 0xFFFFFFFF
MESSAGES = {
    0x0: "nil",
    0x1: "dataspace",
    0x2: "link info",
    0x3: "datatype",
    0x4: "fill value old",
    0x5: "fill value",
    0x6: "link",
    0x7: "external files",
    0x8: "layout",
    0xA: "group info",
    0xB: "filters",
    0xC: "attribute",
    0xD: "comment",
    0xE: "modification time old",
    0xF: "shared message table",
    0x10: "continuation",
    0x11: "symbol table",
    0x12: "modification time",
    0x13: "B-tree K",
    0x14: "driver info",
    0x18: "metadata cache image",
    0x15: "attribute info",
    0x16: "reference count",
    0x17: "file space info",
}
CLASSES = (
    "integer",
    "real",
    "time",
    "text",
    "bitfield",
    "opaque",
    "compound",
    "reference",
    "enumeration",
    "variable-length",
    "array",
    "complex",
)
FILTERS = {1: "deflate", 2: "shuffle", 3: "fletcher32", 4: "szip", 5: "nbit", 6: "scaleoffset"}
INDEXES = {1: "single chunk", 2: "implicit", 3: "fixed array", 4: "extensible array", 5: "v2 B-tree"}


class WalkError(Exception):
    """A structure that cannot be followed."""


def lookup3(data: bytes) -> int:
    """Return Bob Jenkins' lookup3 hash (hashlittle, initial value 0), the checksum of the HDF5 metadata."""

    def rot(x: int, k: int) -> int:
        return ((x << k) | (x >> (32 - k))) & MASK

    n = len(data)
    a = b = c = (0xDEADBEEF + n) & MASK
    i = 0
    while n > 12:
        a = (a + int.from_bytes(data[i : i + 4], "little")) & MASK
        b = (b + int.from_bytes(data[i + 4 : i + 8], "little")) & MASK
        c = (c + int.from_bytes(data[i + 8 : i + 12], "little")) & MASK
        a = ((a - c) & MASK) ^ rot(c, 4)
        c = (c + b) & MASK
        b = ((b - a) & MASK) ^ rot(a, 6)
        a = (a + c) & MASK
        c = ((c - b) & MASK) ^ rot(b, 8)
        b = (b + a) & MASK
        a = ((a - c) & MASK) ^ rot(c, 16)
        c = (c + b) & MASK
        b = ((b - a) & MASK) ^ rot(a, 19)
        a = (a + c) & MASK
        c = ((c - b) & MASK) ^ rot(b, 4)
        b = (b + a) & MASK
        i += 12
        n -= 12
    if n == 0:
        return c
    tail = data[i:].ljust(12, b"\0")
    a = (a + int.from_bytes(tail[0:4], "little")) & MASK
    b = (b + int.from_bytes(tail[4:8], "little")) & MASK
    c = (c + int.from_bytes(tail[8:12], "little")) & MASK
    c = ((c ^ b) - rot(b, 14)) & MASK
    a = ((a ^ c) - rot(c, 11)) & MASK
    b = ((b ^ a) - rot(a, 25)) & MASK
    c = ((c ^ b) - rot(b, 16)) & MASK
    a = ((a ^ c) - rot(c, 4)) & MASK
    b = ((b ^ a) - rot(a, 14)) & MASK
    return ((c ^ b) - rot(b, 24)) & MASK


def bytes_for(value: int) -> int:
    """Return the bytes that hold an unsigned value (the library's H5VM_limit_enc_size)."""
    return (max(value, 1).bit_length() - 1) // 8 + 1


class Cursor:
    """Little-endian values read one after the other from bytes."""

    def __init__(self, data: bytes, start: int = 0) -> None:
        self.data = data
        self.at = start

    def u(self, n: int) -> int:
        """Return the next unsigned integer of n bytes."""
        return int.from_bytes(self.take(n), "little")

    def take(self, n: int) -> bytes:
        """Return the next n bytes."""
        if self.at + n > len(self.data):
            raise WalkError(f"{n} bytes wanted at {self.at} of a block of {len(self.data)}")
        self.at += n
        return self.data[self.at - n : self.at]


class Walker:
    """The walk of one file."""

    def __init__(self, path: Path) -> None:
        self.file = open(path, "rb")
        self.size = path.stat().st_size
        self.found: Counter[str] = Counter()
        self.problems: list[str] = []
        self.blocks: list[tuple[int, int, int, int, str]] = []
        self.extents: list[tuple[int, int, int]] = []  # the data: address, bytes, address of the dataset's header
        self.unchecked: list[tuple[int, int, str]] = []  # metadata without a checksum: address, bytes, name
        self.names: dict[int, str] = {}  # the name of a link to each header
        self.current = -1  # the header walked
        self.seen: set[int] = set()
        self.only_contract = False  # leave out the chunk index of a dataset whose filters HDFor refuses
        self.base = 0
        self.osize = self.lsize = 8
        self.undefined = -1
        self.k = {0: 16, 1: 32}  # half the children a node of a version 1 B-tree has room for, of groups and of chunks

    def read(self, address: int, n: int) -> bytes:
        """Return n bytes at an address."""
        if address < 0 or n < 0 or self.base + address + n > self.size:
            raise WalkError(f"{n} bytes at address {address} lie outside the file of {self.size}")
        self.file.seek(self.base + address)
        return self.file.read(n)

    def check(self, address: int, data: bytes, stored: int, name: str) -> None:
        """Verify a checksum."""
        self.blocks.append((address, len(data), -1, stored, name))
        if lookup3(data) != stored:
            self.problems.append(f"the checksum of the {name} at {address} fails")

    def walk(self) -> None:
        """Walk the whole file."""
        offset = 0
        while offset + 8 <= self.size:
            if self.read(offset, 8) == SIGNATURE:
                break
            offset = max(512, 2 * offset)
        else:
            raise WalkError("no HDF5 signature")
        head = self.read(offset, min(160, self.size - offset))
        version = head[8]
        self.found[f"superblock {version}"] += 1
        if version < 2:
            self.osize, self.lsize = head[13], head[14]
            self.k[0] = int.from_bytes(head[18:20], "little")
            if version == 1:
                self.k[1] = int.from_bytes(head[24:26], "little")
            c = Cursor(head, 24 + (4 if version == 1 else 0))
            self.base = c.u(self.osize)
            c.take(3 * self.osize)
            c.take(self.osize)
            root = c.u(self.osize)
        elif version < 4:
            self.osize, self.lsize = head[9], head[10]
            c = Cursor(head, 12)
            self.base = c.u(self.osize)
            extension, _, root = c.u(self.osize), c.u(self.osize), c.u(self.osize)
            self.check(offset - self.base, head[: c.at], c.u(4), f"superblock {version}")
            self.undefined = (1 << 8 * self.osize) - 1
            if extension != self.undefined:
                self.header(extension)
        else:
            raise WalkError(f"superblock version {version}")
        self.undefined = (1 << 8 * self.osize) - 1
        self.header(root)

    # object headers

    def header(self, address: int) -> None:
        """Walk an object header and what its messages point to."""
        todo = [address]
        while todo:
            at = todo.pop()
            if at in self.seen:
                continue
            self.seen.add(at)
            self.current = at
            todo += self.one_header(at)

    def one_header(self, address: int) -> list[int]:
        """Walk one object header; return the addresses of the headers it links."""
        messages: list[tuple[int, int, bytes]] = []
        if self.read(address, 4) == b"OHDR":
            self.found["object header 2"] += 1
            c = Cursor(self.read(address, 6), 5)
            flags = c.u(1)
            fixed = 6 + (16 if flags & 0x20 else 0) + (4 if flags & 0x10 else 0)
            wide = 1 << (flags & 3)
            size = Cursor(self.read(address + fixed, wide)).u(wide)
            data = self.read(address, fixed + wide + size + 4)
            self.check(address, data[:-4], int.from_bytes(data[-4:], "little"), "object header 2")
            chunks = [data[fixed + wide : -4]]
            while chunks:
                c = Cursor(chunks.pop(0))
                extra = 6 if flags & 4 else 4
                while c.at + extra <= len(c.data):
                    kind, n, mflags = c.u(1), c.u(2), c.u(1)
                    if flags & 4:
                        c.u(2)
                    body = c.take(n)
                    messages.append((kind, mflags, body))
                    if kind == 0x10:
                        p = Cursor(body)
                        where, length = p.u(self.osize), p.u(self.lsize)
                        block = self.read(where, length)
                        if block[:4] != b"OCHK":
                            raise WalkError(f"no OCHK at {where}")
                        self.check(where, block[:-4], int.from_bytes(block[-4:], "little"), "continuation block 2")
                        chunks.append(block[4:-4])
        else:
            c = Cursor(self.read(address, 16))
            version, _, count, _, size = c.u(1), c.u(1), c.u(2), c.u(4), c.u(4)
            if version != 1:
                raise WalkError(f"no object header at {address}")
            self.found["object header 1"] += 1
            chunks = [self.read(address + 16, size)]
            while chunks and len(messages) < count:
                c = Cursor(chunks.pop(0))
                while c.at + 8 <= len(c.data) and len(messages) < count:
                    kind, n, mflags = c.u(2), c.u(2), c.u(1)
                    c.take(3)
                    body = c.take(n)
                    messages.append((kind, mflags, body))
                    if kind == 0x10:
                        p = Cursor(body)
                        chunks.append(self.read(p.u(self.osize), p.u(self.lsize)))
        return self.messages(messages)

    def messages(self, messages: list[tuple[int, int, bytes]]) -> list[int]:
        """Walk the messages of a header; return the addresses of the headers it links."""
        links: list[int] = []
        rank, refused = 0, False
        layout = b""
        for kind, flags, body in messages:
            name = MESSAGES.get(kind, f"message {kind}")
            if flags & 2:
                self.found[f"shared message {body[0]}"] += 1
                continue
            if kind in (0x0, 0x10, 0x11, 0x12, 0x16, 0xD, 0xE, 0x13):
                self.found[name] += 1
            elif kind == 0x1:
                rank = len(self.dataspace(body))
            elif kind == 0x3:
                self.datatype(body)
            elif kind == 0x8:
                layout = body
            elif kind == 0xB:
                refused = self.filters(body)
            elif kind == 0xC:
                self.attribute(body)
            elif kind == 0x4:
                self.found[name] += 1
            else:
                self.found[f"{name} {body[0]}"] += 1
            if kind == 0x11:
                c = Cursor(body)
                links += self.symbol_table(c.u(self.osize), c.u(self.osize))
            elif kind == 0x6:
                links += self.link(body)
            elif kind == 0x2:
                c = Cursor(body, 2 + (8 if body[1] & 1 else 0))
                heap, tree = c.u(self.osize), c.u(self.osize)
                if heap != self.undefined:
                    for message in self.dense(heap, tree, 5, 4, 7):
                        links += self.link(message)
            elif kind == 0x15:
                c = Cursor(body, 2 + (2 if body[1] & 1 else 0))
                heap, tree = c.u(self.osize), c.u(self.osize)
                if heap != self.undefined:
                    for message in self.dense(heap, tree, 8, 0, 8):
                        self.attribute(message)
        if layout:
            self.layout(layout, rank, refused and self.only_contract)
        return links

    def dataspace(self, body: bytes) -> list[int]:
        """Count a dataspace; return its dimensions."""
        version, rank = body[0], body[1]
        kind = "simple" if rank else "scalar"
        if version == 2:
            kind = ("scalar", "simple", "null")[body[3]]
        self.found[f"dataspace {version} {kind}"] += 1
        c = Cursor(body, 8 if version == 1 else 4)
        return [c.u(self.lsize) for _ in range(rank)]

    def datatype(self, body: bytes) -> None:
        """Count a datatype."""
        kind = CLASSES[body[0] & 15] if body[0] & 15 < len(CLASSES) else "unknown"
        self.found[f"datatype {body[0] >> 4} {kind}"] += 1

    def attribute(self, body: bytes) -> None:
        """Count an attribute and its type and dataspace."""
        version = body[0]
        self.found[f"attribute {version}"] += 1
        if version > 1 and body[1] & 3:
            self.found["shared message in an attribute"] += 1
            return
        c = Cursor(body, 2)
        n, t, s = c.u(2), c.u(2), c.u(2)
        if version == 3:
            c.u(1)
        pad = (lambda x: (x + 7) // 8 * 8) if version == 1 else (lambda x: x)
        c.take(pad(n))
        self.datatype(c.take(t))
        c.take(pad(t) - t)
        self.dataspace(c.take(s))

    def filters(self, body: bytes) -> bool:
        """Count the filters of a pipeline; return whether HDFor refuses one of them."""
        version, n = body[0], body[1]
        self.found[f"filters {version}"] += 1
        c = Cursor(body, 8 if version == 1 else 2)
        refused = False
        for _ in range(n):
            number = c.u(2)
            length = c.u(2) if version == 1 or number >= 256 else 0
            c.u(2)
            values = c.u(2)
            c.take((length + 7) // 8 * 8 if version == 1 else length)
            c.take(4 * values)
            if version == 1 and values % 2:
                c.take(4)
            self.found[f"filter {FILTERS.get(number, number)}"] += 1
            refused |= number > 3
        return refused

    def link(self, body: bytes) -> list[int]:
        """Count a link; return the address of a hard one."""
        c = Cursor(body, 1)
        flags = c.u(1)
        kind = c.u(1) if flags & 8 else 0
        if flags & 4:
            c.u(8)
        if flags & 16:
            c.u(1)
        name = c.take(c.u(1 << (flags & 3))).decode("utf-8", "replace")
        self.found[f"{ {0: 'hard', 1: 'soft', 64: 'external'}.get(kind, kind) } link"] += 1
        if kind != 0:
            return []
        address = c.u(self.osize)
        self.names.setdefault(address, name)
        return [address]

    # groups with symbol tables

    def symbol_table(self, tree: int, heap: int) -> list[int]:
        """Walk the B-tree and the heap of an old-style group."""
        head = self.read(heap, 8 + 2 * self.lsize + self.osize)
        if head[:4] != b"HEAP":
            raise WalkError(f"no HEAP at {heap}")
        self.found["local heap 0"] += 1
        links = []
        for node in self.tree1(tree, 0, 0):
            data = self.read(node, 8)
            if data[:4] != b"SNOD":
                raise WalkError(f"no SNOD at {node}")
            self.found["symbol table node 1"] += 1
            entry = 2 * self.osize + 24
            c = Cursor(self.read(node + 8, int.from_bytes(data[6:8], "little") * entry))
            while c.at < len(c.data):
                c.u(self.osize)
                where, cache = c.u(self.osize), c.u(4)
                c.take(20)
                self.found[f"{'soft' if cache == 2 else 'hard'} link"] += 1
                if cache != 2:
                    links.append(where)
        return links

    def tree1(self, address: int, kind: int, rank: int, level: int | None = None) -> list[int]:
        """Return the children of the leaves of a version 1 B-tree."""
        c = Cursor(self.read(address, 8 + 2 * self.osize))
        if c.take(4) != b"TREE":
            raise WalkError(f"no TREE at {address}")
        found, at, used = c.u(1), c.u(1), c.u(2)
        if found != kind or (level is not None and at != level):
            raise WalkError(f"B-tree node at {address}: type {found}, level {at}")
        self.found[f"v1 B-tree {'groups' if kind == 0 else 'chunks'}"] += 1
        key = self.lsize if kind == 0 else 8 + 8 * (rank + 1)
        c = Cursor(self.read(address + c.at + 2 * self.osize, used * (key + self.osize) + key))
        room = 2 * self.k[kind]  # the node takes the room of all the children it may have, and of their keys
        self.unchecked.append(
            (
                address,
                8 + 2 * self.osize + room * self.osize + (room + 1) * key,
                f"v1 B-tree {'groups' if kind == 0 else 'chunks'}",
            )
        )
        out = []
        for _ in range(used):
            size = int.from_bytes(c.take(key)[:4], "little")  # of a chunk: its bytes in the file come first in its key
            child = c.u(self.osize)
            out += [child] if at == 0 else self.tree1(child, kind, rank, at - 1)
            if kind == 1 and at == 0:
                self.extents.append((child, size, self.current))
        return out

    # dense storage: fractal heap and version 2 B-tree

    def dense(self, heap: int, tree: int, kind: int, skip: int, idsize: int) -> list[bytes]:
        """Return the objects of a fractal heap that a version 2 B-tree lists."""
        read = self.heap(heap)
        return [read(record[skip : skip + idsize]) for record in self.tree2(tree, kind)]

    def heap(self, address: int):
        """Walk a fractal heap; return the function that reads an object by its identifier."""
        o, n = self.osize, self.lsize
        size = 26 + 12 * n + 3 * o
        data = self.read(address, size)
        c = Cursor(data)
        if c.take(4) != b"FRHP":
            raise WalkError(f"no FRHP at {address}")
        self.found[f"fractal heap {c.u(1)}"] += 1
        idsize, filters, flags, largest = c.u(2), c.u(2), c.u(1), c.u(4)
        if filters:
            self.found["filtered fractal heap"] += 1
            raise WalkError("filtered fractal heap")
        c.u(n)
        huge = c.u(o)
        c.take(n + o + 8 * n)
        width, start, direct, bits, _, root, rows = c.u(2), c.u(n), c.u(n), c.u(2), c.u(2), c.u(o), c.u(2)
        self.check(address, data[: c.at], c.u(4), "fractal heap header")
        offset = (bits + 7) // 8
        length = min(bytes_for(direct), bytes_for(largest))
        if 1 + offset + length > idsize:
            raise WalkError(f"heap identifiers of {idsize} bytes, {1 + offset + length} needed")
        blocks: list[tuple[int, int, int]] = []

        def block(where: int, size: int, first: int) -> None:
            head = self.read(where, 5 + o + offset + (4 if flags & 2 else 0))
            if head[:4] != b"FHDB":
                raise WalkError(f"no FHDB at {where}")
            self.found["fractal heap direct block 0"] += 1
            if flags & 2:
                raw = self.read(where, size)
                at = len(head) - 4
                stored = int.from_bytes(raw[at : at + 4], "little")
                self.blocks.append((where, size, at, stored, "fractal heap direct block"))
                if lookup3(raw[:at] + b"\0\0\0\0" + raw[at + 4 :]) != stored:
                    self.problems.append(f"the checksum of the fractal heap direct block at {where} fails")
            blocks.append((first, size, where))

        def indirect(where: int, rows: int, first: int) -> None:
            top = direct.bit_length() - start.bit_length() + 2
            n_direct, n_indirect = min(rows, top) * width, max(rows - top, 0) * width
            raw = self.read(where, 5 + o + offset + (n_direct + n_indirect) * o + 4)
            c = Cursor(raw)
            if c.take(4) != b"FHIB":
                raise WalkError(f"no FHIB at {where}")
            self.found["fractal heap indirect block 0"] += 1
            self.check(where, raw[:-4], int.from_bytes(raw[-4:], "little"), "fractal heap indirect block")
            c.take(1 + o + offset)
            for row in range(rows):
                size = start << max(row - 1, 0)
                for _ in range(width):
                    child = c.u(o)
                    if child != self.undefined:
                        if row < top:
                            block(child, size, first)
                        else:
                            indirect(child, size.bit_length() - (start * width).bit_length() + 1, first)
                    first += size

        if root != self.undefined:
            if rows:
                indirect(root, rows, 0)
            else:
                block(root, start, 0)

        def read(identifier: bytes) -> bytes:
            kind = identifier[0] >> 4 & 3
            if kind == 0:
                c = Cursor(identifier, 1)
                at, n_bytes = c.u(offset), c.u(length)
                for first, size, where in blocks:
                    if first <= at and at + n_bytes <= first + size:
                        return self.read(where + at - first, n_bytes)
                raise WalkError(f"heap object at {at} of {n_bytes} bytes lies in no block")
            if kind == 1:
                self.found["fractal heap huge object"] += 1
                key = int.from_bytes(identifier[1 : 1 + n], "little")
                for record in self.tree2(huge, 1):
                    c = Cursor(record)
                    where, n_bytes, number = c.u(o), c.u(n), c.u(n)
                    if number == key:
                        return self.read(where, n_bytes)
                raise WalkError(f"huge object {key} not found")
            self.found["fractal heap tiny object"] += 1
            return identifier[1 : 2 + (identifier[0] & 15)]

        return read

    def tree2(self, address: int, kind: int) -> list[bytes]:
        """Return the records of a version 2 B-tree."""
        o = self.osize
        data = self.read(address, 22 + o + self.lsize)
        c = Cursor(data)
        if c.take(4) != b"BTHD":
            raise WalkError(f"no BTHD at {address}")
        c.u(1)
        found, size, record, depth = c.u(1), c.u(4), c.u(2), c.u(2)
        c.u(2)
        root, count = c.u(o), c.u(2)
        total = c.u(self.lsize)
        self.check(address, data[: c.at], c.u(4), "v2 B-tree header")
        if found != kind:
            raise WalkError(f"v2 B-tree at {address}: type {found}, {kind} wanted")
        self.found[f"v2 B-tree type {kind}"] += 1
        most = [(size - 10) // record]
        wide = bytes_for(most[0])
        total_most, total_wide = [most[0]], [0]
        for level in range(1, depth + 1):
            pointer = o + wide + total_wide[level - 1]
            most.append((size - 10 - pointer) // (record + pointer))
            total_most.append((most[level] + 1) * total_most[level - 1] + most[level])
            total_wide.append(bytes_for(total_most[level]))
        out: list[bytes] = []

        def node(where: int, level: int, n: int) -> None:
            pointer = o + wide + total_wide[level - 1] if level else 0
            used = 6 + n * record + ((n + 1) * pointer if level else 0)
            raw = self.read(where, used + 4)
            if raw[:4] != (b"BTIN" if level else b"BTLF"):
                raise WalkError(f"no v2 B-tree node at {where}")
            self.check(where, raw[:-4], int.from_bytes(raw[-4:], "little"), "v2 B-tree node")
            records = [raw[6 + i * record : 6 + (i + 1) * record] for i in range(n)]
            if level == 0:
                out.extend(records)
                return
            c = Cursor(raw, 6 + n * record)
            for i in range(n + 1):
                child, held = c.u(o), c.u(wide)
                c.take(total_wide[level - 1])
                node(child, level - 1, held)
                out.extend(records[i : i + 1])

        if total:
            node(root, depth, count)
        if len(out) != total:
            raise WalkError(f"v2 B-tree at {address}: {len(out)} records, {total} declared")
        return out

    # raw data

    def layout(self, body: bytes, rank: int, is_left_out: bool) -> None:
        """Count the layout of a dataset and walk its chunk index."""
        version = body[0]
        if version < 3:
            kind = body[2]
        elif version < 6:  # 5 (HDF5 2.0): as 4, the size of a filtered chunk in 8 bytes in its index
            kind = body[1]
        else:
            self.found[f"layout {version}"] += 1
            return
        name = ("compact", "contiguous", "chunked", "virtual")[kind]
        self.found[f"layout {version} {name}"] += 1
        if kind == 1 and version >= 3:
            c = Cursor(body, 2)
            address, size = c.u(self.osize), c.u(self.lsize)
            if address != self.undefined:
                self.extents.append((address, size, self.current))
        if kind != 2 or is_left_out:
            return
        if version < 3:
            tree, c = Cursor(body, 8).u(self.osize), None
        elif version == 3:
            c = Cursor(body, 3)
            tree = c.u(self.osize)
        else:
            c = Cursor(body, 2)
            flags, n, wide = c.u(1), c.u(1), c.u(1)
            chunk = [c.u(wide) for _ in range(n)]
            index = c.u(1)
            self.found[f"chunks by {INDEXES.get(index, index)}"] += 1
            if index == 1:  # a single chunk: its bytes in the file, if filtered, else those of the chunk
                size = c.u(self.lsize) if flags & 2 else 0
                if flags & 2:
                    c.u(4)
                else:
                    size = 1
                    for d in chunk:
                        size *= d
                address = c.u(self.osize)
                if address != self.undefined:
                    self.extents.append((address, size, self.current))
            if index == 3:
                c.u(1)
                where = c.u(self.osize)
                if where != self.undefined:
                    whole = 1
                    for d in chunk:
                        whole *= d
                    self.fixed_array(where, whole)
            del flags, chunk
            return
        if tree != self.undefined:
            self.tree1(tree, 1, rank)

    def chunk_entries(self, raw: bytes, entry: int, whole: int) -> None:
        """Note the chunks a part of a fixed array lists: address, then, if they are filtered, bytes and filter mask."""
        for at in range(0, len(raw) - entry + 1, entry):
            c = Cursor(raw, at)
            address = c.u(self.osize)
            size = c.u(entry - self.osize - 4) if entry > self.osize else whole
            if address != self.undefined:
                self.extents.append((address, size, self.current))

    def fixed_array(self, address: int, whole: int = 0) -> None:
        """Walk the fixed array that lists the chunks of a dataset (`whole`: the bytes of a chunk not filtered)."""
        data = self.read(address, 12 + self.lsize + self.osize)
        c = Cursor(data)
        if c.take(4) != b"FAHD":
            raise WalkError(f"no FAHD at {address}")
        c.u(2)
        entry, bits, count, where = c.u(1), c.u(1), c.u(self.lsize), c.u(self.osize)
        self.check(address, data[: c.at], c.u(4), "fixed array header")
        self.found["fixed array 0"] += 1
        if where == self.undefined:
            return
        head = 6 + self.osize
        page = 1 << bits
        if count <= page:
            raw = self.read(where, head + count * entry + 4)
            self.check(where, raw[:-4], int.from_bytes(raw[-4:], "little"), "fixed array data block")
            self.chunk_entries(raw[head:-4], entry, whole)
            return
        self.found["fixed array pages"] += 1
        pages = (count + page - 1) // page
        mapped = (pages + 7) // 8
        raw = self.read(where, head + mapped + 4)
        self.check(where, raw[:-4], int.from_bytes(raw[-4:], "little"), "fixed array data block")
        at = where + len(raw)
        for i in range(pages):
            n = min(page, count - i * page) * entry
            if raw[head + i // 8] >> (7 - i % 8) & 1:
                block = self.read(at, n + 4)
                self.check(at, block[:-4], int.from_bytes(block[-4:], "little"), "fixed array page")
                self.chunk_entries(block[:-4], entry, whole)
            at += n + 4


def file_map(walker: Walker) -> list[tuple[int, int, str, str]]:
    """Return what a walked file is made of, by address: (address, bytes, `meta` or `data`, name); the name of data is that
    of a link to its dataset."""
    out = [(a, n, "meta", name.replace(" ", "_")) for a, n, _, _, name in walker.blocks]
    out += [(a, n, "meta", name.replace(" ", "_")) for a, n, name in walker.unchecked]
    out += [(a, n, "data", walker.names.get(h, f"header_{h}")) for a, n, h in walker.extents]
    return sorted(out)


def contract_keys(page: Path, written: bool = False) -> set[str]:
    """Return the keys in backticks of the first column of the tables of a page; with `written`, only those whose last
    column (Written) does not start with "no"."""
    keys: set[str] = set()
    for line in page.read_text().splitlines():
        if line.startswith("| `"):
            cells = [cell.strip() for cell in line.strip().strip("|").split("|")]
            if written and cells[-1].lower().startswith("no"):
                continue
            keys.update(re.findall(r"`([^`]+)`", cells[0]))
    return keys


def main() -> int:
    """Run the command line."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("files", nargs="+", type=Path)
    parser.add_argument("--contract", type=Path, help="the page whose tables list the keys allowed")
    parser.add_argument("--written", action="store_true", help="with --contract: the keys HDFor writes only")
    parser.add_argument("--blocks", action="store_true", help="list the checksummed blocks")
    parser.add_argument("--map", action="store_true", help="list the blocks of metadata and the data, by address")
    args = parser.parse_args()
    total: Counter[str] = Counter()
    failed = 0
    n_blocks = 0
    for path in args.files:
        walker = Walker(path)
        try:
            walker.walk()
        except (WalkError, IndexError, RecursionError) as error:
            walker.problems.append(str(error) or type(error).__name__)
        total += walker.found
        n_blocks += len(walker.blocks)
        for problem in walker.problems[:5]:
            print(f"FAIL {path}: {problem}")
        failed += bool(walker.problems)
        if args.blocks:
            for address, size, hole, stored, name in walker.blocks:
                print(f"{address} {size} {hole} {stored} {name}")
        if args.map:
            for start, size, kind, name in file_map(walker):
                print(f"{start} {size} {kind} {name}")
    if args.blocks or args.map:
        return 1 if failed else 0
    allowed = contract_keys(args.contract, args.written) if args.contract else None
    for key, n in sorted(total.items()):
        mark = "" if allowed is None or key in allowed else "   NOT WRITTEN, SAYS THE CONTRACT" if args.written else "   NOT IN THE CONTRACT"
        print(f"{n:9d}  {key}{mark}")
    unknown = [k for k in total if allowed is not None and k not in allowed]
    print(f"walk: {len(args.files)} files, {failed} failed, {n_blocks} checksums", end=", ")
    print(f"{len(total)} structures, {len(unknown)} unknown")
    return 1 if failed or unknown else 0


if __name__ == "__main__":
    sys.exit(main())
