"""HTTPS with a CA bundle that is there.

The frozen gw is built on another machine, and its Python looks for the CA
certificates where that machine keeps them.  Each call finds a bundle for
itself: the certifi a onefile binary unpacks is gone when the process ends,
so no path to it may outlive a call, in the environment or anywhere else.
"""

from __future__ import annotations

import os
import ssl
import urllib.error
import urllib.request
from pathlib import Path
from urllib.parse import urlsplit

from .layout import GwError

BUNDLES = (
    "/etc/ssl/certs/ca-certificates.crt",   # debian, ubuntu
    "/etc/pki/tls/certs/ca-bundle.crt",     # rhel, fedora
    "/etc/ssl/ca-bundle.pem",               # opensuse
    "/etc/ssl/cert.pem",                    # macos, alpine
)


def ca_bundle() -> str:
    """The first CA bundle that exists, or "" for Python's own choice."""
    for p in (os.environ.get("SSL_CERT_FILE", ""), *BUNDLES):
        if p and Path(p).is_file():
            return p
    try:
        import certifi
        return certifi.where() if Path(certifi.where()).is_file() else ""
    except ImportError:
        return ""


def why(e: BaseException) -> str:
    """A network failure in a few words."""
    if isinstance(e, urllib.error.HTTPError):
        return f"HTTP {e.code}"
    if isinstance(e, urllib.error.URLError) and isinstance(e.reason, BaseException):
        return why(e.reason)
    if isinstance(e, urllib.error.URLError):
        return str(e.reason)
    if isinstance(e, ssl.SSLCertVerificationError):
        return e.verify_message
    if isinstance(e, TimeoutError):
        return "timed out"
    return getattr(e, "strerror", None) or str(e) or type(e).__name__


def urlopen(req: str | urllib.request.Request, timeout: float):
    """urllib's, with certificates it can find.  An answer with an error
    status raises HTTPError; no answer raises GwError."""
    try:
        ctx = ssl.create_default_context(cafile=ca_bundle() or None)
        return urllib.request.urlopen(req, timeout=timeout, context=ctx)
    except urllib.error.HTTPError:
        raise
    except OSError as e:
        url = req if isinstance(req, str) else req.full_url
        raise GwError(f"could not reach {urlsplit(url).hostname}: {why(e)}") from e
