"""Print the CID of a file under the unixfs-v1-2025 (IPIP-0499) profile.

CIDv1, sha2-256, base32; 1 MiB raw leaves; balanced dag-pb UnixFS File
nodes of at most 1024 links. This matches ``ipfs-car pack --no-wrap``.
"""

import base64
import hashlib
import sys

CHUNK_SIZE = 1 << 20
MAX_LINKS = 1024
RAW = 0x55
DAG_PB = 0x70


def varint(n: int) -> bytes:
    out = bytearray()
    while True:
        byte = n & 0x7F
        n >>= 7
        out.append(byte | (0x80 if n else 0))
        if not n:
            return bytes(out)


def field_varint(number: int, value: int) -> bytes:
    return varint(number << 3) + varint(value)


def field_bytes(number: int, value: bytes) -> bytes:
    return varint(number << 3 | 2) + varint(len(value)) + value


def cid_bytes(codec: int, block: bytes) -> bytes:
    return bytes([0x01, codec, 0x12, 0x20]) + hashlib.sha256(block).digest()


def file_node(children):
    """children: (cid, cumulative block size, file bytes) per link."""
    links = b"".join(
        field_bytes(
            2, field_bytes(1, cid) + field_bytes(2, b"") + field_varint(3, tsize)
        )
        for cid, tsize, _ in children
    )
    filesize = sum(size for _, _, size in children)
    unixfs = (
        field_varint(1, 2)
        + field_varint(3, filesize)
        + b"".join(field_varint(4, size) for _, _, size in children)
    )
    block = links + field_bytes(1, unixfs)
    tsize = len(block) + sum(t for _, t, _ in children)
    return cid_bytes(DAG_PB, block), tsize, filesize


def stream_cid(stream) -> str:
    level = []
    while True:
        chunk = stream.read(CHUNK_SIZE)
        if not chunk and level:
            break
        level.append((cid_bytes(RAW, chunk), len(chunk), len(chunk)))
        if not chunk:
            break
    while len(level) > 1:
        level = [
            file_node(level[i : i + MAX_LINKS]) for i in range(0, len(level), MAX_LINKS)
        ]
    return "b" + base64.b32encode(level[0][0]).decode("ascii").lower().rstrip("=")


def file_cid(path: str) -> str:
    with open(path, "rb") as f:
        return stream_cid(f)


if __name__ == "__main__":
    print(file_cid(sys.argv[1]))
