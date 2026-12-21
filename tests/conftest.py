import json
import sys
from pathlib import Path

import pytest


PROJECT_ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(PROJECT_ROOT))


def pytest_addoption(parser):
    rdma = parser.getgroup("rdma")
    rdma.addoption(
        "--rdma-packet-capture",
        metavar="PATH",
        default=None,
        help=("write RDMA ingress and egress packets as a direction-marked "
              "text2pcap ASCII capture"),
    )
    troom = parser.getgroup("troom")
    troom.addoption(
        "--troom-params",
        metavar="JSON",
        default=None,
        help=("override these parameters in every TROOM unit the tests build, "
              "to run a suite as another configuration: "
              "--troom-params='{\"pl_arbiter\": \"in-order\"}'. A test's own "
              "value of the same key is replaced too."),
    )


def pytest_configure(config):
    raw = config.getoption("--troom-params")
    try:
        values = json.loads(raw) if raw is not None else {}
    except json.JSONDecodeError as error:
        raise pytest.UsageError(f"Invalid --troom-params: {error}") from error
    if not isinstance(values, dict):
        raise pytest.UsageError("--troom-params requires a JSON object")
    config.troom_overrides = values


@pytest.fixture(autouse=True)
def troom_overrides(request, monkeypatch):
    """Limit configuration sweeps to each test and restore the constructor."""
    values = request.config.troom_overrides
    if values:
        from troom.types import HasTRoomParams

        original = HasTRoomParams.__init__

        def init_with_overrides(self, params):
            original(self, dict(params, **values))

        monkeypatch.setattr(HasTRoomParams, '__init__', init_with_overrides)
    return values


def pytest_report_header(config):
    if config.troom_overrides:
        return f"TROOM parameters overridden: {config.troom_overrides}"
    return None
