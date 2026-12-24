#!/usr/bin/env python3
"""Prints what a Mac's crash report says of the thread that crashed.

usage: crash.py REPORT.ips
"""
import json
import sys

with open(sys.argv[1]) as f:
    head = json.loads(f.readline())
    body = json.load(f)
print(head.get("app_name"), head.get("timestamp"), body.get("exception"), body.get("termination"), body.get("asi"))
images = body["usedImages"]
for thread in body["threads"]:
    if thread.get("triggered"):
        for frame in thread["frames"][:25]:
            image = images[frame["imageIndex"]]
            print(f"  {image.get('name', '?')} {frame.get('symbol', hex(frame['imageOffset']))} {frame.get('sourceFile', '')}:{frame.get('sourceLine', '')}")
