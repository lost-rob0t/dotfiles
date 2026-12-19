#!/usr/bin/env python3
"""fido2-keyfile: derive a stable keyfile from a FIDO2 token (hmac-secret).

Enroll once with the token plugged in, then re-derive the same 32-byte secret
whenever the token is connected and touched.  The keyfile is consumed by
KeePassXC (Database Settings -> Security -> Key File) or any tool accepting a
raw key file, so the token acts as a second factor for local secrets.

State lives in $XDG_STATE_HOME/fido2-keyfile/<slot>.json (salt + credential
id) and the derived secret is written to <slot>.keyfile (0600).
"""

import argparse
import base64
import getpass
import json
import os
import sys
from pathlib import Path

from fido2.client import (
    DefaultClientDataCollector,
    Fido2Client,
    UserInteraction,
)
from fido2.cose import ES256
from fido2.ctap2.extensions import HmacSecretExtension
from fido2.hid import CtapHidDevice

RP_ID = "fido2-keyfile.local"
ORIGIN = "https://" + RP_ID
DEFAULT_SLOT = os.environ.get("FIDO2_KEYFILE_SLOT", "keepassxc")
SALT_LEN = 32


class CliInteraction(UserInteraction):
    def prompt_up(self) -> None:
        print(">>> Touch your FIDO key...", file=sys.stderr)

    def request_pin(self, permissions, rp_id) -> str | None:
        return getpass("FIDO key PIN (empty to cancel): ") or None

    def request_uv(self, permissions, rp_id) -> bool:
        return True


def state_dir() -> Path:
    root = Path(os.environ.get("XDG_STATE_HOME", Path.home() / ".local/state"))
    path = root / "fido2-keyfile"
    path.mkdir(parents=True, exist_ok=True)
    return path


def slot_paths(slot: str) -> tuple[Path, Path]:
    base = state_dir()
    return base / f"{slot}.json", base / f"{slot}.keyfile"


def open_client(device: CtapHidDevice) -> Fido2Client:
    return Fido2Client(
        device,
        DefaultClientDataCollector(ORIGIN),
        user_interaction=CliInteraction(),
        extensions=[HmacSecretExtension(allow_hmac_secret=True)],
    )


def find_device() -> CtapHidDevice:
    devices = list(CtapHidDevice.list_devices())
    if not devices:
        sys.exit("fido2-keyfile: no FIDO device found; plug in the key and retry.")
    return devices[0]


def b64(data: bytes) -> str:
    return base64.urlsafe_b64encode(data).decode()


def unb64(data: str) -> bytes:
    return base64.urlsafe_b64decode(data)


def write_keyfile(keyfile: Path, secret: bytes) -> None:
    keyfile.parent.mkdir(parents=True, exist_ok=True)
    keyfile.write_bytes(secret)
    keyfile.chmod(0o600)


def derive_secret(client: Fido2Client, state: dict) -> bytes:
    options = {
        "rpId": RP_ID,
        "challenge": os.urandom(32),
        "allowCredentials": [
            {"type": "public-key", "id": unb64(state["credential_id"])}
        ],
        "userVerification": "discouraged",
        "timeout": 60000,
        "extensions": {"hmacGetSecret": {"salt1": unb64(state["salt"])}},
    }
    selection = client.get_assertion(options)
    assertion = selection.get_assertions()[0]
    output = (assertion.auth_data.extensions or {}).get("hmacGetSecret")
    if output is None:
        sys.exit("fido2-keyfile: token did not return an hmac-secret output")
    return output.output1


def cmd_enroll(args) -> int:
    state_path, keyfile = slot_paths(args.slot)
    if state_path.exists() and not args.force:
        sys.exit(
            f"fido2-keyfile: slot {args.slot!r} already enrolled at {state_path}"
            " (use --force to re-enroll)"
        )
    client = open_client(find_device())
    salt = os.urandom(SALT_LEN)
    options = {
        "rp": {"id": RP_ID, "name": "fido2-keyfile"},
        "user": {"id": os.urandom(16), "name": f"fido2-keyfile:{args.slot}"},
        "challenge": os.urandom(32),
        "pubKeyCredParams": [{"type": "public-key", "alg": ES256.ALGORITHM}],
        "timeout": 60000,
        "authenticatorSelection": {
            "residentKey": "discouraged",
            "userVerification": "discouraged",
        },
        "extensions": {"hmacCreateSecret": True},
    }
    response = client.make_credential(options)
    if response.client_extension_results.get("hmacCreateSecret") is not True:
        sys.exit("fido2-keyfile: token did not enable hmac-secret on this credential")
    state = {
        "slot": args.slot,
        "rp_id": RP_ID,
        "salt": b64(salt),
        "credential_id": b64(bytes(response.raw_id)),
    }
    state_path.write_text(json.dumps(state, indent=2) + "\n")
    state_path.chmod(0o600)
    secret = derive_secret(client, state)
    write_keyfile(keyfile, secret)
    print(f"enrolled slot {args.slot!r}; keyfile at {keyfile}")
    return 0


def cmd_derive(args) -> int:
    state_path, keyfile = slot_paths(args.slot)
    if not state_path.exists():
        sys.exit(
            f"fido2-keyfile: slot {args.slot!r} is not enrolled;"
            " run `fido2-keyfile enroll` first"
        )
    client = open_client(find_device())
    secret = derive_secret(client, json.loads(state_path.read_text()))
    write_keyfile(keyfile, secret)
    print(f"keyfile refreshed at {keyfile}")
    return 0


def cmd_list(_args) -> int:
    for device in CtapHidDevice.list_devices():
        print(f"device: {device}")
    for state_path in sorted(state_dir().glob("*.json")):
        keyfile = state_path.with_suffix(".keyfile")
        print(
            f"slot: {state_path.stem} state={state_path}"
            f" keyfile={keyfile} present={keyfile.exists()}"
        )
    return 0


def main() -> int:
    parser = argparse.ArgumentParser(description="FIDO2 hmac-secret keyfile manager")
    sub = parser.add_subparsers(dest="command", required=True)

    p_enroll = sub.add_parser("enroll", help="enroll a slot and write its keyfile")
    p_enroll.add_argument("slot", nargs="?", default=DEFAULT_SLOT)
    p_enroll.add_argument("--force", action="store_true")
    p_enroll.set_defaults(func=cmd_enroll)

    p_derive = sub.add_parser("derive", help="refresh the keyfile from the token")
    p_derive.add_argument("slot", nargs="?", default=DEFAULT_SLOT)
    p_derive.set_defaults(func=cmd_derive)

    p_list = sub.add_parser("list", help="list devices and slots")
    p_list.set_defaults(func=cmd_list)

    args = parser.parse_args()
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main())
