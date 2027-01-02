#!/usr/bin/env python3
"""Regression tests for the Qtile issue bundle (#5 #6 #7 #212 #166 #167)."""

from __future__ import annotations

import os
import runpy
import sys
import tempfile
import types
import unittest
from collections import Counter
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[3]
QTILE_DIR = ROOT / ".config" / "qtile"
CONFIG_ORG = QTILE_DIR / "qtile-ai.org"
CONFIG_PY = QTILE_DIR / "config.py"
CONTROL_PY = QTILE_DIR / "qtile_control.py"


class _LazyCall:
    def __init__(self, path, args=(), kwargs=None, func=None):
        self.path = tuple(path)
        self.args = tuple(args)
        self.kwargs = dict(kwargs or {})
        self.func = func

    def __call__(self, *args, **kwargs):
        return _LazyCall(
            self.path,
            args,
            {**self.kwargs, **kwargs},
            self.func,
        )

    def when(self, *args, **kwargs):
        return self


class _LazyFunction:
    def __init__(self, func, kwargs=None):
        self.func = func
        self.kwargs = dict(kwargs or {})

    def __call__(self, *args, **kwargs):
        return _LazyCall(
            ("function", getattr(self.func, "__name__", "fn")),
            args,
            {**self.kwargs, **kwargs},
            self.func,
        )


class _LazyProxy:
    def __init__(self, path=()):
        self.path = tuple(path)

    def __getattr__(self, name):
        if name.startswith("__"):
            raise AttributeError(name)
        return _LazyProxy(self.path + (name,))

    def __getitem__(self, item):
        return _LazyProxy(self.path + (item,))

    def __call__(self, *args, **kwargs):
        return _LazyCall(self.path, args, kwargs)

    def when(self, *args, **kwargs):
        return self


class _LazyRoot(_LazyProxy):
    def __getattr__(self, name):
        if name == "function":
            def _function(func=None, **kwargs):
                if func is None:
                    return lambda fn: _LazyFunction(fn, kwargs)
                return _LazyFunction(func, kwargs)
            return _function
        return super().__getattr__(name)


class _Match:
    def __init__(self, **kwargs):
        self.kwargs = kwargs

    def compare(self, client):
        for key, value in self.kwargs.items():
            if key == "func":
                if not value(client):
                    return False
            elif key == "title":
                if getattr(client, "name", None) != value:
                    return False
            elif key == "wm_class":
                classes = [
                    str(item).casefold()
                    for item in (getattr(client, "wm_class", None) or ())
                ]
                if str(value).casefold() not in classes:
                    return False
            elif key == "wm_type":
                if getattr(client, "wm_type", None) != value:
                    return False
            elif key == "wm_instance_class":
                classes = getattr(client, "wm_class", None) or ()
                if not classes or classes[0] != value:
                    return False
            elif key == "net_wm_pid":
                if getattr(client, "pid", None) != value:
                    return False
        return True


class _Key:
    def __init__(self, modifiers, key, *commands, desc=None, **kwargs):
        self.modifiers = list(modifiers)
        self.key = key
        self.commands = list(commands)
        self.desc = desc
        self.kwargs = kwargs


class _KeyChord:
    def __init__(self, modifiers, key, submappings=(), name=None, desc=None, **kwargs):
        self.modifiers = list(modifiers)
        self.key = key
        self.submappings = list(submappings)
        self.name = name
        self.desc = desc
        self.kwargs = kwargs


class _Group:
    def __init__(self, name, layout="monadtall", label="", **kwargs):
        self.name = name
        self.layout_name = layout
        self.label = label
        self.windows = []


class _ScratchPad(_Group):
    def __init__(self, name="scratchpad", dropdowns=None, **kwargs):
        super().__init__(name, **kwargs)
        self.dropdowns = list(dropdowns or ())


class _DropDown:
    def __init__(self, name, cmd, **kwargs):
        self.name = name
        self.command = cmd
        self.kwargs = kwargs
        self.match = kwargs.get("match")


class _Layout:
    def __init__(self, **kwargs):
        self.kwargs = kwargs
        self.name = kwargs.get("name", self.__class__.__name__.lower())


class _Floating(_Layout):
    default_float_rules = [
        _Match(wm_type="utility"),
        _Match(wm_type="dialog"),
        _Match(wm_class="notification"),
    ]

    def __init__(self, **kwargs):
        super().__init__(**kwargs)
        self.float_rules = list(kwargs.get("float_rules", self.default_float_rules))
        self.fullscreen_border_width = kwargs.get("fullscreen_border_width")
        self.border_width = kwargs.get("border_width")


class _Widget:
    def __init__(self, *args, **kwargs):
        self.args = args
        self.__dict__.update(kwargs)


class _WidgetFactory:
    def __init__(self):
        self.classes = {}

    def __getattr__(self, name):
        if name.startswith("__"):
            raise AttributeError(name)
        if name not in self.classes:
            self.classes[name] = type(name, (_Widget,), {})
        return self.classes[name]


class _FakeWindow:
    def __init__(self, wm_class=(), name="", wm_type=None, transient=False):
        self.wm_class = list(wm_class)
        self.name = name
        self.wm_type = wm_type
        self._transient = transient
        self.window = self

    def get_wm_class(self):
        return self.wm_class

    def get_wm_transient_for(self):
        return 1 if self._transient else None

    def get_wm_type(self):
        return self.wm_type

    def is_transient_for(self):
        return 1 if self._transient else None


def _load_config():
    subscribed = []

    class _HookEvent:
        def __init__(self, name):
            self.name = name

        def __call__(self, func):
            subscribed.append((self.name, func.__name__))
            return func

    class _HookSubscribe:
        def __getattr__(self, name):
            return _HookEvent(name)

    class _Logger:
        def warning(self, *args, **kwargs):
            pass

        def error(self, *args, **kwargs):
            pass

        def exception(self, *args, **kwargs):
            pass

    widget_mod = types.ModuleType("libqtile.widget")
    widget_factory = _WidgetFactory()
    widget_mod.Spacer = _Widget
    widget_mod.__getattr__ = widget_factory.__getattr__

    layout_mod = types.ModuleType("libqtile.layout")
    layout_mod.Floating = _Floating
    for name in ("MonadTall", "MonadWide", "Matrix", "Bsp", "RatioTile", "Max"):
        setattr(layout_mod, name, type(name, (_Layout,), {}))

    config_mod = types.ModuleType("libqtile.config")
    for obj in (_Key, _KeyChord, _Match, _Group, _ScratchPad, _DropDown):
        setattr(config_mod, obj.__name__.lstrip("_"), obj)
    for name in ("Drag", "Click", "Rule", "Screen"):
        setattr(config_mod, name, type(name, (), {"__init__": lambda self, *a, **k: None}))

    lazy_mod = types.ModuleType("libqtile.lazy")
    lazy_mod.lazy = _LazyRoot()
    log_mod = types.ModuleType("libqtile.log_utils")
    log_mod.logger = _Logger()
    hook_mod = types.ModuleType("libqtile.hook")
    hook_mod.subscribe = _HookSubscribe()

    libqtile = types.ModuleType("libqtile")
    libqtile.layout = layout_mod
    libqtile.bar = types.ModuleType("libqtile.bar")
    libqtile.widget = widget_mod
    libqtile.hook = hook_mod
    libqtile.config = config_mod
    libqtile.lazy = lazy_mod
    libqtile.log_utils = log_mod

    telemetry = types.ModuleType("qtile_telemetry")
    telemetry.install_telemetry = lambda config_globals: None
    telemetry.telemetry_event = lambda *args, **kwargs: None

    stubs = {
        "libqtile": libqtile,
        "libqtile.layout": layout_mod,
        "libqtile.bar": libqtile.bar,
        "libqtile.widget": widget_mod,
        "libqtile.config": config_mod,
        "libqtile.lazy": lazy_mod,
        "libqtile.log_utils": log_mod,
        "libqtile.hook": hook_mod,
        "psutil": types.ModuleType("psutil"),
        "qtile_telemetry": telemetry,
    }

    with mock.patch.dict(sys.modules, stubs, clear=False):
        sys.path.insert(0, str(QTILE_DIR))
        try:
            # Import real helpers under the normal environment before the
            # sandbox HOME is applied for config.py path expansion.
            import qtile_ai_windows  # noqa: F401
            import qtile_control  # noqa: F401
            import qtile_workflows  # noqa: F401

            with tempfile.TemporaryDirectory() as tmp:
                env = {"HOME": tmp, "USER": "unseen"}
                with mock.patch.dict(os.environ, env, clear=False):
                    with mock.patch(
                        "subprocess.run",
                        return_value=types.SimpleNamespace(returncode=0),
                    ):
                        config_globals = runpy.run_path(str(CONFIG_PY))
        finally:
            sys.path.remove(str(QTILE_DIR))

    return config_globals, subscribed


CONFIG, SUBSCRIBED = _load_config()


def _command_names(key):
    names = []
    for command in key.commands:
        if isinstance(command, _LazyCall):
            if command.path and command.path[0] == "function" and command.func is not None:
                names.append(f"function:{command.func.__name__}")
            else:
                names.append(".".join(str(part) for part in command.path))
        elif isinstance(command, _LazyFunction):
            names.append(f"function:{command.func.__name__}")
        else:
            names.append(repr(command))
    return names


def _top_level_pairs():
    return [(tuple(key.modifiers), key.key, key) for key in CONFIG["keys"]]


def _assert_unique_scope(test, mappings):
    pairs = [(tuple(key.modifiers), key.key) for key in mappings]
    duplicates = {pair: count for pair, count in Counter(pairs).items() if count > 1}
    test.assertEqual(duplicates, {})
    for key in mappings:
        if isinstance(key, _KeyChord):
            _assert_unique_scope(test, key.submappings)


class QtileIssueBundleTests(unittest.TestCase):
    def test_floating_rules_are_only_in_floating_layout(self):
        self.assertNotIn(("client_new", "set_floating"), SUBSCRIBED)
        self.assertNotIn("set_floating", [name for _event, name in SUBSCRIBED])
        for path in (CONFIG_ORG, CONFIG_PY):
            source = path.read_text(encoding="utf-8")
            self.assertNotIn("floating_types", source)
            self.assertNotIn("def set_floating(", source)
            self.assertNotIn("lazy.window.kill()", source)

        rules = CONFIG["floating_layout"].float_rules
        matches = [rule.kwargs for rule in rules]
        self.assertIn({"wm_type": "dialog"}, matches)
        self.assertIn({"wm_class": "notification"}, matches)
        self.assertIn({"title": "pinentry"}, matches)
        self.assertIn({"wm_class": "confirm"}, matches)
        self.assertIn({"title": "org-capture"}, matches)
        self.assertIn({"title": "floating"}, matches)

        transient_rules = [rule for rule in rules if "func" in rule.kwargs]
        self.assertTrue(any(
            rule.compare(_FakeWindow(transient=True))
            and not rule.compare(_FakeWindow(transient=False))
            for rule in transient_rules
        ))

    def test_key_bindings_are_unique_and_tab_cycles_once(self):
        _assert_unique_scope(self, CONFIG["keys"])
        pairs = _top_level_pairs()
        tab_pairs = [(modifiers, key) for modifiers, key, _key in pairs if key == "Tab"]
        self.assertEqual(
            Counter(tab_pairs),
            Counter({
                (("mod4",), "Tab"): 1,
                (("mod4", "shift"), "Tab"): 1,
                (("mod1",), "Tab"): 1,
                (("mod1", "shift"), "Tab"): 1,
            }),
        )
        tab_commands = {
            (modifiers, key): _command_names(key_obj)
            for modifiers, key, key_obj in pairs
            if key == "Tab"
        }
        self.assertEqual(tab_commands[(("mod4",), "Tab")], ["screen.next_group"])
        self.assertEqual(tab_commands[(("mod4", "shift"), "Tab")], ["screen.prev_group"])
        self.assertEqual(tab_commands[(("mod1",), "Tab")], ["screen.next_group"])
        self.assertEqual(tab_commands[(("mod1", "shift"), "Tab")], ["screen.prev_group"])

    def test_shift_arrows_move_between_screens_and_h_l_shuffle_layout(self):
        pairs = {(modifiers, key): key_obj for modifiers, key, key_obj in _top_level_pairs()}
        right = pairs[(("mod4", "shift"), "Right")]
        left = pairs[(("mod4", "shift"), "Left")]
        self.assertEqual(_command_names(right), ["function:window_to_next_screen"])
        self.assertEqual(right.commands[0].kwargs, {"switch_screen": True})
        self.assertEqual(_command_names(left), ["function:window_to_previous_screen"])
        self.assertEqual(left.commands[0].kwargs, {"switch_screen": True})
        self.assertEqual(_command_names(pairs[(("mod4", "shift"), "h")]), ["layout.shuffle_left"])
        self.assertEqual(_command_names(pairs[(("mod4", "shift"), "l")]), ["layout.shuffle_right"])
        for path in (CONFIG_ORG, CONFIG_PY):
            source = path.read_text(encoding="utf-8")
            self.assertNotIn("swap_left()", source)
            self.assertNotIn("swap_right()", source)

    def test_focus_bindings_use_layout_neutral_previous_next(self):
        pairs = {(modifiers, key): key_obj for modifiers, key, key_obj in _top_level_pairs()}
        expected = {
            "h": "layout.previous",
            "k": "layout.previous",
            "Left": "layout.previous",
            "Up": "layout.previous",
            "l": "layout.next",
            "j": "layout.next",
            "Right": "layout.next",
            "Down": "layout.next",
        }
        for key_name, command in expected.items():
            self.assertEqual(_command_names(pairs[(("mod4",), key_name)])[0:1], [command])
        for path in (CONFIG_ORG, CONFIG_PY):
            source = path.read_text(encoding="utf-8")
            for bad in (
                "lazy.layout.left()",
                "lazy.layout.right()",
                "lazy.layout.up()",
                "lazy.layout.down()",
            ):
                self.assertNotIn(bad, source)

    def test_kill_binding_is_guarded_and_still_kills_focused_window(self):
        helper = CONFIG["kill_focused_window"]
        self.assertEqual(helper.func.__name__, "kill_focused_window")

        class _EmptyQtile:
            current_window = None

        helper.func(_EmptyQtile())  # must be a no-op

        killed = []
        focused = types.SimpleNamespace(kill=lambda: killed.append(True))

        class _FocusedQtile:
            current_window = focused

        helper.func(_FocusedQtile())
        self.assertEqual(killed, [True])
        pairs = {(modifiers, key): key_obj for modifiers, key, key_obj in _top_level_pairs()}
        self.assertEqual(
            _command_names(pairs[(("mod4",), "q")]),
            ["function:kill_focused_window"],
        )
        self.assertEqual(
            _command_names(pairs[(("mod4", "shift"), "q")]),
            ["function:kill_focused_window"],
        )

    def test_screen_movement_helpers_ignore_empty_workspace(self):
        class _Qtile:
            current_window = None
            screens = []
            current_screen = None

        CONFIG["window_to_previous_screen"](_Qtile(), switch_screen=True)
        CONFIG["window_to_next_screen"](_Qtile(), switch_screen=True)

    def test_mpris2_disables_pango_markup_for_untrusted_metadata(self):
        widgets = CONFIG["init_widgets_list"]()
        mpris = [widget for widget in widgets if widget.__class__.__name__ == "Mpris2"]
        self.assertEqual(len(mpris), 1)
        self.assertIs(mpris[0].markup, False)
        control_source = CONTROL_PY.read_text(encoding="utf-8")
        start = control_source.index("widget.Mpris2(")
        end = control_source.index("),", start)
        self.assertIn("markup=False", control_source[start:end])
        for path in (CONFIG_ORG, CONFIG_PY):
            source = path.read_text(encoding="utf-8")
            start = source.index("widget.Mpris2(")
            end = source.index("),", start)
            self.assertIn("markup=False", source[start:end])

    def test_chatgpt_desktop_routes_to_ai_group_three(self):
        for wm_classes in (
            ("ChatGPT", "ChatGPT"),
            ("chatgpt", "chatgpt"),
            ("chatgpt-desktop",),
            ("openai-codex-electron",),
        ):
            with self.subTest(wm_classes=wm_classes):
                window = _FakeWindow(wm_classes, "ChatGPT")
                self.assertEqual(CONFIG["routed_group"](window), "3")
                self.assertEqual(CONFIG["AI_GROUP"], "3")

    def test_super_x_org_capture_binding_reaches_dropdown(self):
        pairs = {(modifiers, key): key_obj for modifiers, key, key_obj in _top_level_pairs()}
        binding = pairs[(("mod4",), "x")]
        command = binding.commands[0]
        self.assertIsInstance(command, _LazyCall)
        self.assertEqual(command.path, ("group", "editorPad", "dropdown_toggle"))
        self.assertEqual(command.args, ("org-capture",))

        pads = {
            group.name: group
            for group in CONFIG["groups"]
            if isinstance(group, _ScratchPad)
        }
        dropdowns = {dropdown.name: dropdown for dropdown in pads["editorPad"].dropdowns}
        capture = dropdowns["org-capture"]
        self.assertTrue(str(capture.command).endswith("/.config/qtile/scripts/org-capture.sh"))
        self.assertEqual(capture.match.kwargs.get("title"), "org-capture")
        self.assertIs(capture.kwargs.get("on_focus_lost_hide"), False)


if __name__ == "__main__":
    unittest.main()
