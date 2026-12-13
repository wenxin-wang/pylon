"""Manage long-lived contained-agent v2 boxes with rootless Podman and Guix profiles."""

from pylon.box.config import BoxError, HostConfig, HostGitHubApp, HostPaseo, Layout
from pylon.box.lifecycle import (
    add_repo,
    box_status,
    create_box,
    enter_box,
    list_boxes,
    rebuild_box,
    refresh_paseo,
    start_box,
    stop_box,
    sync_auth,
)

__all__ = [
    "BoxError",
    "HostConfig",
    "HostGitHubApp",
    "HostPaseo",
    "Layout",
    "add_repo",
    "box_status",
    "create_box",
    "enter_box",
    "list_boxes",
    "rebuild_box",
    "refresh_paseo",
    "start_box",
    "stop_box",
    "sync_auth",
]
