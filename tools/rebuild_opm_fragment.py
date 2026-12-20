#!/usr/bin/env python3
"""Rebuild dOPF.json - the OPM repository fragment (the initial listing).

The fragment's RepositoryFileSize/RepositoryFileHash describe the zip OPM
serves for this release - here the GitHub tag archive itself, the very zip
the update manifest's DownloadZipURL hands out - so the fragment can only be
rebuilt once the tag exists. CI runs this on every 'v*' tag push (see
.github/workflows/opm-update.yml), right after the manifest step, and
commits both files to main together. Locally, against a pre-downloaded
archive:
  rebuild_opm_fragment.py --zip <archive.zip>

RepositoryDate is the run time as a TDateTime - the value the previous
refreshes wrote by hand from the machine clock (00:22:57 local for the
4.0.0.0 one, seconds before its commit).

Usage:
  rebuild_opm_fragment.py [--expect-tag vX.Y.Z.W] [--zip PATH]
"""
import datetime
import hashlib
import json
import os
import sys
import tempfile
import time
import urllib.request
import xml.etree.ElementTree as ET

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LPK = os.path.join(REPO, "packages", "dopfrt.lpk")
OUT = os.path.join(REPO, "dOPF.json")
SLUG = "pascal-libs/dopf"
PKG_NAME = "dOPF"
CATEGORY = "DataControls"

COMMUNITY_DESCRIPTION = ("Sleek, intuitive, and fast object persistence "
                         "(opf/orm) for faster and easier database development")
DESCRIPTION = "Object Persistence Framework"
AUTHOR = "Silvio Clécio - https://github.com/silvioprog"
LICENSE = ("See the file LICENSE, included in this distribution, for "
           "details about the copyright.")
LAZ_COMPAT = "Trunk, 3.6.0, 3.4.0, 3.2.0, 3.0.0, 2.2.4"
FPC_COMPAT = "Trunk, 3.2.2, 3.2.0"
WIDGETSETS = "cocoa, gtk2, gtk3, qt, qt5, qt6, win32/win64, noGui"
DEPENDS = "FCL"


def lpk_version():
    root = ET.parse(LPK).getroot()
    v = root.find("./Package/Version")
    if v is None:
        sys.exit("no Package/Version element in " + LPK)

    def attr(name):
        return int(v.get(name, "0"))

    return attr("Major"), attr("Minor"), attr("Release"), attr("Build")


def tdatetime(tm):
    """Delphi/Lazarus TDateTime (days since 1899-12-30, local time)."""
    d = datetime.datetime(*tm[:6])
    epoch = datetime.datetime(1899, 12, 30)
    return (d - epoch).total_seconds() / 86400.0


def fragment_text(version, size, md5, date):
    def jstr(s):
        return json.dumps(s, ensure_ascii=False)

    lines = [
        "{",
        "  \"PackageData0\" : {",
        "    \"Name\" : %s," % jstr(PKG_NAME),
        "    \"DisplayName\" : %s," % jstr(PKG_NAME),
        "    \"Category\" : %s," % jstr(CATEGORY),
        "    \"CommunityDescription\" : %s," % jstr(COMMUNITY_DESCRIPTION),
        "    \"ExternalDependecies\" : \"\",",
        "    \"OrphanedPackage\" : 0,",
        "    \"RepositoryFileName\" : %s," % jstr(PKG_NAME + ".zip"),
        "    \"RepositoryFileSize\" : %d," % size,
        "    \"RepositoryFileHash\" : %s," % jstr(md5),
        "    \"RepositoryDate\" : %s," % repr(date),
        "    \"PackageBaseDir\" : %s," % jstr("dopf" + "\\/"),
        "    \"HomePageURL\" : %s," % jstr("https://github.com/%s" % SLUG),
        "    \"DownloadURL\" : %s," % jstr(
            "https://raw.githubusercontent.com/%s/main/update_dOPF.json" % SLUG),
        "    \"SVNURL\" : \"\"",
        "  },",
        "  \"PackageFiles0\" : [",
        "    {",
        "      \"Name\" : %s," % jstr("dopfrt.lpk"),
        "      \"Description\" : %s," % jstr(DESCRIPTION),
        "      \"Author\" : %s," % jstr(AUTHOR),
        "      \"License\" : %s," % jstr(LICENSE),
        "      \"RelativeFilePath\" : %s," % jstr("packages" + "\\/"),
        "      \"VersionAsString\" : %s," % jstr(version),
        "      \"LazCompatibility\" : %s," % jstr(LAZ_COMPAT),
        "      \"FPCCompatibility\" : %s," % jstr(FPC_COMPAT),
        "      \"SupportedWidgetSet\" : %s," % jstr(WIDGETSETS),
        "      \"PackageType\" : 3,",
        "      \"DependenciesAsString\" : %s" % jstr(DEPENDS),
        "    }",
        "  ]",
        "}",
    ]
    return ("\r\n".join(lines)).encode("utf-8")


def fetch_archive(url, tmpdir):
    path = os.path.join(tmpdir, "archive.zip")
    print("downloading", url)
    urllib.request.urlretrieve(url, path)
    return path


def main():
    argv = sys.argv[1:]
    expect_tag = argv[argv.index("--expect-tag") + 1] if "--expect-tag" in argv else None
    zip_path = argv[argv.index("--zip") + 1] if "--zip" in argv else None

    major, minor, release, build = lpk_version()
    version = "%d.%d.%d.%d" % (major, minor, release, build)
    if expect_tag:
        tag = expect_tag[1:] if expect_tag.startswith("v") else expect_tag
        if tag != version:
            sys.exit("tag %s does not match lpk version %s - fix the lpk "
                     "or the tag before releasing" % (expect_tag, version))

    with tempfile.TemporaryDirectory() as tmpdir:
        if zip_path:
            if not os.path.isfile(zip_path):
                sys.exit("no such archive: " + zip_path)
        else:
            url = "https://github.com/%s/archive/refs/tags/v%s.zip" % (SLUG, version)
            try:
                zip_path = fetch_archive(url, tmpdir)
            except Exception as e:
                sys.exit("cannot download %s (%s) - does the tag exist yet?"
                         % (url, e))
        raw = open(zip_path, "rb").read()
    size, md5 = len(raw), hashlib.md5(raw).hexdigest()
    date = tdatetime(time.localtime())

    new = fragment_text(version, size, md5, date)
    json.loads(new.decode("utf-8"))  # sanity: still valid JSON
    old = open(OUT, "rb").read() if os.path.exists(OUT) else None
    if old == new:
        print("fragment already up to date:", version)
        return
    with open(OUT, "wb") as f:
        f.write(new)
    print("updated", os.path.relpath(OUT, REPO), "->", version,
          "(%d bytes, md5 %s)" % (size, md5))


if __name__ == "__main__":
    main()
