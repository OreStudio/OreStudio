"""Tests of fetch_engine_packages.py over file:// urls."""
import hashlib
import json
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import fetch_engine_packages as fetcher  # noqa: E402


@pytest.fixture
def release(tmp_path, monkeypatch):
    """A published package, a manifest that names it, and an empty cache."""
    asset = tmp_path / "release" / "ore-9-gpu.tar.gz"
    asset.parent.mkdir()
    asset.write_bytes(b"engine")
    manifest = tmp_path / "manifest.json"

    def publish(sha256):
        manifest.write_text(json.dumps({"packages": [
            {"file": asset.name, "engine_version": "9-gpu", "sha256": sha256,
             "url": asset.as_uri()},
            {"file": "ore-9.tar.gz", "engine_version": "9", "sha256": "0"}]}))

    publish(hashlib.sha256(b"engine").hexdigest())
    monkeypatch.setattr(fetcher, "MANIFEST", manifest)
    monkeypatch.setenv("ORES_ENGINE_PACKAGE_CACHE", str(tmp_path / "cache"))
    return asset, publish, tmp_path / "vendor"


def test_a_fetched_package_is_vendored(release):
    asset, _, vendor = release
    fetcher.main([str(vendor), "9-gpu"])
    assert (vendor / asset.name).read_bytes() == b"engine"


def test_a_cached_package_is_not_downloaded_again(release):
    asset, _, vendor = release
    fetcher.main([str(vendor), "9-gpu"])
    (vendor / asset.name).unlink()
    asset.unlink()
    fetcher.main([str(vendor), "9-gpu"])
    assert (vendor / asset.name).read_bytes() == b"engine"


def test_a_package_with_another_sha256_is_refused(release):
    asset, publish, vendor = release
    publish("0" * 64)
    with pytest.raises(SystemExit, match="sha256"):
        fetcher.main([str(vendor), "9-gpu"])
    assert not (vendor / asset.name).exists()
    assert not any((vendor.parent / "cache").iterdir())


def test_a_damaged_cache_file_is_replaced(release):
    asset, _, vendor = release
    cache = vendor.parent / "cache"
    cache.mkdir()
    (cache / asset.name).write_bytes(b"partial")
    fetcher.main([str(vendor), "9-gpu"])
    assert (vendor / asset.name).read_bytes() == b"engine"


def test_a_version_with_no_url_is_refused(release):
    _, _, vendor = release
    with pytest.raises(SystemExit, match="No package to fetch for 9"):
        fetcher.main([str(vendor), "9"])
