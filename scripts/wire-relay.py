#!/usr/bin/env python3
"""Relay tramp-rpc-server stdio with fixed one-way latency, logging each frame.

Run in place of the server binary.  Every length-prefixed MessagePack frame is
forwarded unchanged DELAY after it arrived, without limiting throughput, and
described by one JSON line in the log.
"""

import argparse
import json
import os
import queue
import struct
import subprocess
import sys
import threading
import time
from typing import Any


def unpack(data: bytes, pos: int = 0) -> tuple[Any, int]:
    """Decode one MessagePack object; return it and the next position."""
    tag = data[pos]
    pos += 1

    def number(fmt):
        size = struct.calcsize(fmt)
        return struct.unpack_from(fmt, data, pos)[0], pos + size

    def raw(size, start, text):
        value = data[start:start + size]
        return (value.decode("utf-8", "replace") if text else value), start + size

    def array(size, start):
        items = []
        for _ in range(size):
            item, start = unpack(data, start)
            items.append(item)
        return items, start

    def mapping(size, start):
        items = {}
        for _ in range(size):
            key, start = unpack(data, start)
            value, start = unpack(data, start)
            items[key if isinstance(key, (str, int)) else repr(key)] = value
        return items, start

    if tag < 0x80:
        return tag, pos
    if tag < 0x90:
        return mapping(tag & 0x0F, pos)
    if tag < 0xA0:
        return array(tag & 0x0F, pos)
    if tag < 0xC0:
        return raw(tag & 0x1F, pos, True)
    if tag >= 0xE0:
        return tag - 0x100, pos
    if tag in (0xC0, 0xC2, 0xC3):
        return {0xC0: None, 0xC2: False, 0xC3: True}[tag], pos
    scalars = {0xCA: ">f", 0xCB: ">d", 0xCC: ">B", 0xCD: ">H", 0xCE: ">I",
               0xCF: ">Q", 0xD0: ">b", 0xD1: ">h", 0xD2: ">i", 0xD3: ">q"}
    if tag in scalars:
        return number(scalars[tag])
    sized = {0xC4: (">B", raw, False), 0xC5: (">H", raw, False),
             0xC6: (">I", raw, False), 0xD9: (">B", raw, True),
             0xDA: (">H", raw, True), 0xDB: (">I", raw, True)}
    if tag in sized:
        fmt, read, text = sized[tag]
        size, start = number(fmt)
        return read(size, start, text)
    if tag in (0xDC, 0xDD):
        return array(*number(">H" if tag == 0xDC else ">I"))
    if tag in (0xDE, 0xDF):
        return mapping(*number(">H" if tag == 0xDE else ">I"))
    raise ValueError(f"unsupported MessagePack tag {tag:#x}")


def describe(direction, payload):
    message, _ = unpack(payload)
    entry = {"dir": direction, "id": message.get("id"), "bytes": len(payload) + 4}
    if direction == "up":
        entry["kind"] = "request"
        entry["method"] = message["method"]
        params = message.get("params")
        if isinstance(params, dict):
            args = params.get("args")
            if message["method"] == "process.run":
                entry["detail"] = " ".join([str(params.get("cmd"))] + [str(a) for a in args or []])
            elif "path" in params:
                entry["detail"] = str(params["path"])
    elif "method" in message:
        entry["kind"] = "notification"
        entry["method"] = message["method"]
    else:
        entry["kind"] = "error" if message.get("error") else "reply"
    return entry


def read_exact(fd, size):
    data = b""
    while len(data) < size:
        chunk = os.read(fd, size - len(data))
        if not chunk:
            return None
        data += chunk
    return data


def write_all(fd, data):
    view = memoryview(data)
    while view:
        view = view[os.write(fd, view):]


def pump(src, dst, direction, delay, log):
    """Forward frames from SRC to DST, each DELAY seconds after its arrival."""
    pending = queue.Queue()

    def deliver():
        while (item := pending.get()) is not None:
            due, frame = item
            if (wait := due - time.monotonic()) > 0:
                time.sleep(wait)
            try:
                write_all(dst, frame)
            except OSError:
                return

    sender = threading.Thread(target=deliver, daemon=True)
    sender.start()
    while (header := read_exact(src, 4)) is not None:
        payload = read_exact(src, struct.unpack(">I", header)[0])
        if payload is None:
            break
        due = time.monotonic() + delay
        entry = {"time": time.time(), **describe(direction, payload)}
        os.write(log, (json.dumps(entry) + "\n").encode())
        pending.put((due, header + payload))
    pending.put(None)
    sender.join()
    os.close(dst)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--one-way-ms", type=float, default=0)
    parser.add_argument("--log", required=True)
    parser.add_argument("server")
    parser.add_argument("server_args", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    log = os.open(args.log, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o600)
    child = subprocess.Popen([args.server, *args.server_args],
                             stdin=subprocess.PIPE, stdout=subprocess.PIPE)
    delay = args.one_way_ms / 1000
    threading.Thread(target=pump, daemon=True,
                     args=(sys.stdin.fileno(), child.stdin.fileno(), "up", delay, log)).start()
    pump(child.stdout.fileno(), sys.stdout.fileno(), "down", delay, log)
    sys.exit(child.wait())


if __name__ == "__main__":
    main()
