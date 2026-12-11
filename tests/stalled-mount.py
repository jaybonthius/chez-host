import errno
import os
import select
import socket
import struct
import subprocess
import sys

LOOKUP, FORGET, GETATTR, RELEASE, FLUSH, INIT, INTERRUPT, CREATE, BATCH_FORGET = 1, 2, 3, 18, 25, 26, 36, 35, 42
IN_HEADER = struct.Struct("<IIQQIIIHH")
OUT_HEADER = struct.Struct("<IiQ")
ATTR = struct.Struct("<QQQQQQIIIIIIIIII")
ROOT, CREATED = 1, 2
LONG = 3600


def attributes(node):
    mode = 0o40755 if node == ROOT else 0o100600
    return ATTR.pack(node, 0, 0, 0, 0, 0, 0, 0, 0, mode, 1, os.getuid(), os.getgid(), 0, 4096, 0)


def mount(mountpoint):
    ours, theirs = socket.socketpair(socket.AF_UNIX, socket.SOCK_STREAM)
    env = dict(os.environ, _FUSE_COMMFD=str(theirs.fileno()))
    subprocess.run(["fusermount3", "-o", "fsname=stalled", "--", mountpoint],
                   env=env, pass_fds=[theirs.fileno()], check=True)
    theirs.close()
    _, fds, _, _ = socket.recv_fds(ours, 1, 1)
    ours.close()
    return fds[0]


def reply(fd, unique, error=0, body=b""):
    os.write(fd, OUT_HEADER.pack(OUT_HEADER.size + len(body), -error, unique) + body)


# A create that holds up every thread of the test would otherwise hang it.
def wait_for_release():
    ready, _, _ = select.select([sys.stdin], [], [], 10)
    if ready:
        sys.stdin.readline()
        return "released"
    return "timed out"


def serve(fd):
    while True:
        try:
            request = os.read(fd, 1 << 20)
        except OSError as e:
            if e.errno == errno.ENODEV:
                return
            if e.errno in (errno.EINTR, errno.ENOENT):
                continue
            raise
        _, opcode, unique, node, _, _, _, _, _ = IN_HEADER.unpack_from(request)
        if opcode == INIT:
            major, minor = struct.unpack_from("<II", request, IN_HEADER.size)
            reply(fd, unique, body=struct.pack("<IIIIHHIIHHII24x", 7, min(minor, 31), 0, 0, 0, 0, 4096, 1, 0, 0, 0, 0))
            print("mounted", flush=True)
        elif opcode == LOOKUP:
            reply(fd, unique, errno.ENOENT)
        elif opcode == GETATTR:
            reply(fd, unique, body=struct.pack("<QII", LONG, 0, 0) + attributes(node))
        elif opcode == CREATE:
            print("creating", flush=True)
            outcome = wait_for_release()
            entry = struct.pack("<QQQQII", CREATED, 0, LONG, LONG, 0, 0) + attributes(CREATED)
            reply(fd, unique, body=entry + struct.pack("<QIi", 0, 0, 0))
            print(outcome, flush=True)
        elif opcode in (FLUSH, RELEASE):
            reply(fd, unique)
        elif opcode in (FORGET, BATCH_FORGET, INTERRUPT):
            pass
        else:
            reply(fd, unique, errno.ENOSYS)


serve(mount(sys.argv[1]))
