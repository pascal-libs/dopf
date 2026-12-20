#!/usr/bin/env python3
"""Regenerate update_dOPF.json - the OPM external update manifest.

The manifest's Version must always equal the version of the lpk that ships
inside the archive it points to, otherwise OPM keeps offering the same
"update" forever. This script is the single place that derives the manifest
from packages/dopfrt.lpk. CI runs it on every 'v*' tag push (see
.github/workflows/opm-update.yml) and commits the result, so a release is:
bump the lpk version, tag v<version>, push.

The layout is what the OPM "Create JSON for updates" dialog emits, including
its constant InternalVersion of 1: OPM decides the update by comparing the
Version strings, it only reads InternalVersion together with ForceNotify,
which stays false.

Usage:
  update_opm_json.py [--expect-tag vX.Y.Z.W] [--print-version]
"""
import json
import os
import sys
import xml.etree.ElementTree as ET

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LPK = os.path.join(REPO, "packages", "dopfrt.lpk")
OUT = os.path.join(REPO, "update_dOPF.json")
SLUG = "pascal-libs/dopf"
LPK_NAME = "dopfrt.lpk"


def lpk_version():
    root = ET.parse(LPK).getroot()
    v = root.find("./Package/Version")
    if v is None:
        sys.exit("no Package/Version element in " + LPK)

    def attr(name):
        return int(v.get(name, "0"))

    return attr("Major"), attr("Minor"), attr("Release"), attr("Build")


def build_text(major, minor, release, build):
    version = "%d.%d.%d.%d" % (major, minor, release, build)
    tag = "v" + version
    return (
        "{\r\n"
        "  \"UpdateLazPackages\" : [\r\n"
        "    {\r\n"
        "      \"ForceNotify\" : false,\r\n"
        "      \"InternalVersion\" : 1,\r\n"
        "      \"Name\" : %s,\r\n"
        "      \"Version\" : %s\r\n"
        "    }\r\n"
        "  ],\r\n"
        "  \"UpdatePackageData\" : {\r\n"
        "    \"DisableInOPM\" : false,\r\n"
        "    \"DownloadZipURL\" : \"https://github.com/%s/archive/refs/tags/%s.zip\",\r\n"
        "    \"Name\" : \"%s.zip\"\r\n"
        "  }\r\n"
        "}"
    ) % (json.dumps(LPK_NAME), json.dumps(version), SLUG, tag, tag)


def main():
    argv = sys.argv[1:]
    expect_tag = argv[argv.index("--expect-tag") + 1] if "--expect-tag" in argv else None
    print_version = "--print-version" in argv

    major, minor, release, build = lpk_version()
    version = "%d.%d.%d.%d" % (major, minor, release, build)
    if print_version:
        print(version)
        return
    if expect_tag:
        tag = expect_tag[1:] if expect_tag.startswith("v") else expect_tag
        if tag != version:
            sys.exit("tag %s does not match lpk version %s - fix the lpk "
                     "or the tag before releasing" % (expect_tag, version))

    new = build_text(major, minor, release, build).encode("ascii")
    old = open(OUT, "rb").read() if os.path.exists(OUT) else None
    if old == new:
        print("manifest already up to date:", version)
        return
    with open(OUT, "wb") as f:
        f.write(new)
    print("updated", os.path.relpath(OUT, REPO), "->", version)
    if old is not None:
        json.loads(new.decode("ascii"))  # sanity: still valid JSON


if __name__ == "__main__":
    main()
