#!/usr/bin/env python3
"""Set android:extractNativeLibs in a binary AndroidManifest.xml to true/false in place.
Usage: manifest-flag.py <AndroidManifest.xml> <true|false>. Prints the old value. Exits 1 if the attribute is absent."""
import struct, sys
ATTR = 0x010104ea  # android:extractNativeLibs
path, want = sys.argv[1], sys.argv[2] == 'true'
b = bytearray(open(path, 'rb').read())
assert struct.unpack_from('<HHI', b, 0)[0] == 0x0003, 'not binary XML'
o = struct.unpack_from('<H', b, 2)[0]
resmap = []
found = 0
while o < len(b):
    typ, hsz, sz = struct.unpack_from('<HHI', b, o)
    if typ == 0x0180:  # resource map
        resmap = list(struct.unpack_from(f'<{(sz - hsz) // 4}I', b, o + hsz))
    elif typ == 0x0102:  # start element
        ext = o + hsz
        astart, asize, acount = struct.unpack_from('<HHH', b, ext + 8)
        for i in range(acount):
            a = ext + astart + i * asize
            name = struct.unpack_from('<I', b, a + 4)[0]
            if name < len(resmap) and resmap[name] == ATTR:
                vtype, data = b[a + 15], struct.unpack_from('<I', b, a + 16)[0]
                assert vtype == 0x12, f'type {vtype:#x} is not a boolean'
                print('old', 'true' if data else 'false')
                struct.pack_into('<I', b, a + 16, 0xffffffff if want else 0)
                struct.pack_into('<I', b, a + 8, 0xffffffff)  # no raw string value
                found += 1
    o += sz
if not found:
    sys.exit('extractNativeLibs not found')
open(path, 'wb').write(b)
