#!/usr/bin/env python3
"""Fail-closed mutating-work admission for the bootstrap Cascade Live model."""

from __future__ import annotations


def decide(*, mutating: bool, certificate_id: str | None,
           admission_decisions: dict[str, str]) -> tuple[str, str]:
    if not mutating:
        return "allow", "read-only-does-not-require-mutating-admission"
    decision = admission_decisions.get(certificate_id or "")
    if decision and decision.startswith("allow"):
        return "allow", f"certificate:{certificate_id}:{decision}"
    if certificate_id is None:
        return "refuse", "mutating-work-needs-admission-certificate"
    return "refuse", f"certificate-not-admitting:{certificate_id}:{decision or 'unknown'}"
