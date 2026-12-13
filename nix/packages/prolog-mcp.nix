{
  lib,
  makeWrapper,
  python3Packages,
  swi-prolog,
  revision ? "4ae536fd9b1cef8419d1798b5d4cb1569cba3cae",
}:

let
  source = builtins.fetchGit {
    url = "https://github.com/dicelab-rhul/PrologMCP.git";
    rev = revision;
  };
in
python3Packages.buildPythonApplication {
  pname = "prolog-mcp";
  version = "0.1.0";
  pyproject = true;
  src = source;

  build-system = [ python3Packages.hatchling ];
  dependencies = [ python3Packages.mcp ];

  # Upstream keeps harness.pl at the repository root, but its wheel only
  # contains src/prolog_mcp. Point the installed session manager at the
  # immutable pinned source tree rather than relying on a missing wheel file.
  postPatch = ''
    substituteInPlace src/prolog_mcp/session.py \
      --replace-fail \
        '_HARNESS_PL = _HERE.parent.parent / "harness.pl"' \
        '_HARNESS_PL = Path("${source}/harness.pl")'

    # Deadlock fixes (upstream 4ae536f): swipl was spawned with
    # stderr=subprocess.PIPE and nothing ever drained that pipe, while
    # send_command did an unbounded stdout readline. A warning-heavy consult
    # (or any wedged harness) filled the pipe, blocked swipl in
    # anon_pipe_write, and hung the tool call forever; wedged servers
    # accumulated for days. Drain stderr to a per-session file, bound every
    # round-trip with a kill-on-timeout safety net, escalate terminate -> kill
    # in close(), and give run_goal a Python-side bound derived from its own
    # time_limit.
    substituteInPlace src/prolog_mcp/session.py \
      --replace-fail \
        'import re
import shutil' \
        'import re
import select
import shutil'

    substituteInPlace src/prolog_mcp/session.py \
      --replace-fail \
        'TTL_SECONDS      = 30 * 60   # 30 minutes' \
        'TTL_SECONDS      = 30 * 60   # 30 minutes
# Safety net for one harness round-trip. Long goals bound themselves via
# their own time_limit; this exists so a wedged swipl gets killed instead of
# hanging the caller forever. Generous because consult, run_tests, and trace
# have no harness-side time bound; killing those mid-flight would destroy
# legitimate sessions.
COMMAND_TIMEOUT_SECONDS = 600.0'

    substituteInPlace src/prolog_mcp/session.py \
      --replace-fail \
        '        self.process: Optional[subprocess.Popen] = None' \
        '        self.process: Optional[subprocess.Popen] = None
        self._stderr_file = None'

    substituteInPlace src/prolog_mcp/session.py \
      --replace-fail \
        '        harness = _HARNESS_PL.resolve().as_posix()
        self.process = subprocess.Popen(
            ["swipl", "-q", "--no-tty", harness],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            cwd=str(self.temp_dir),
        )' \
        '        harness = _HARNESS_PL.resolve().as_posix()
        # Nothing reads the stderr pipe on the Python side; a warning-heavy
        # consult can exceed the pipe buffer and block swipl mid-consult
        # forever. Drain to a per-session file instead.
        self._stderr_file = open(self.temp_dir / "swipl-stderr.log", "wb")
        self.process = subprocess.Popen(
            ["swipl", "-q", "--no-tty", harness],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=self._stderr_file,
            cwd=str(self.temp_dir),
        )'

    substituteInPlace src/prolog_mcp/session.py \
      --replace-fail \
        '            try:
                self.process.terminate()
                self.process.wait(timeout=5)
            except Exception:
                pass
        if self.temp_dir.exists():' \
        '            try:
                self.process.terminate()
                self.process.wait(timeout=5)
            except Exception:
                try:
                    self.process.kill()
                    self.process.wait(timeout=5)
                except Exception:
                    pass
        if self._stderr_file is not None:
            try:
                self._stderr_file.close()
            except Exception:
                pass
            self._stderr_file = None
        if self.temp_dir.exists():'

    substituteInPlace src/prolog_mcp/session.py \
      --replace-fail \
        '    def send_command(self, cmd: Dict) -> Dict:
        """Send a JSON command and return the JSON response."""
        with self._lock:
            if self.closed:
                raise SessionError("Session is closed")
            if self.process is None or self.process.poll() is not None:
                self.closed = True
                raise SessionError("Prolog subprocess has died")
            self.last_used_at = datetime.now(timezone.utc)
            try:
                line = json.dumps(cmd) + "\n"
                self.process.stdin.write(line.encode())
                self.process.stdin.flush()
                response_line = self.process.stdout.readline()
                if not response_line:
                    self.closed = True
                    raise SessionError("Prolog subprocess closed unexpectedly")
                return json.loads(response_line)
            except SessionError:
                raise
            except Exception as exc:
                self.closed = True
                raise SessionError(f"Communication error: {exc}") from exc' \
        '    def send_command(self, cmd: Dict, timeout: Optional[float] = None) -> Dict:
        """Send a JSON command and return the JSON response."""
        with self._lock:
            if self.closed:
                raise SessionError("Session is closed")
            if self.process is None or self.process.poll() is not None:
                self.closed = True
                raise SessionError("Prolog subprocess has died")
            self.last_used_at = datetime.now(timezone.utc)
            try:
                line = json.dumps(cmd) + "\n"
                self.process.stdin.write(line.encode())
                self.process.stdin.flush()
                wait = timeout if timeout is not None else COMMAND_TIMEOUT_SECONDS
                ready, _, _ = select.select([self.process.stdout], [], [], wait)
                if not ready:
                    self._force_kill(f"no response within {wait}s")
                    raise SessionError(
                        f"Prolog subprocess did not answer within {wait}s"
                    )
                response_line = self.process.stdout.readline()
                if not response_line:
                    self.closed = True
                    raise SessionError("Prolog subprocess closed unexpectedly")
                return json.loads(response_line)
            except SessionError:
                raise
            except Exception as exc:
                self._force_kill(f"communication error: {exc}")
                raise SessionError(f"Communication error: {exc}") from exc

    def _force_kill(self, reason: str) -> None:
        """Kill a wedged subprocess so a hang never leaves an orphaned swipl."""
        self.closed = True
        proc = self.process
        if proc is not None and proc.poll() is None:
            try:
                proc.kill()
                proc.wait(timeout=5)
            except Exception:
                pass
        logger.warning("Killed Prolog subprocess (%s)", reason)
        if self._stderr_file is not None:
            try:
                self._stderr_file.close()
            except Exception:
                pass
            self._stderr_file = None
        shutil.rmtree(self.temp_dir, ignore_errors=True)'

    substituteInPlace src/prolog_mcp/server.py \
      --replace-fail \
        'def _run(session: PrologSession, cmd: Dict) -> Dict:
    """Send a command to the harness subprocess."""
    try:
        return session.send_command(cmd)' \
        'def _run(session: PrologSession, cmd: Dict) -> Dict:
    """Send a command to the harness subprocess."""
    try:
        limit = cmd.get("time_limit")
        timeout = max(float(limit) + 15.0, 1.0) if limit is not None else None
        return session.send_command(cmd, timeout=timeout)'

    # Upstream revision 4ae536f registers handlers with the decorator API
    # (@server.list_tools() etc.) that mcp>=2 removed in favor of
    # constructor injection. Port the registration, keeping the handler
    # bodies untouched.
    substituteInPlace src/prolog_mcp/server.py \
      --replace-fail 'server = Server("prolog-mcp")' 'server = None  # built in _serve(); see _build_server().' \
      --replace-fail '@server.list_tools()
async def list_tools() -> list[types.Tool]:' 'async def _list_tools() -> list[types.Tool]:' \
      --replace-fail '@server.call_tool()
async def call_tool(name: str, arguments: dict) -> list[types.TextContent]:' 'async def _call_tool(name: str, arguments: dict) -> list[types.TextContent]:' \
      --replace-fail '@server.list_prompts()
async def list_prompts() -> list[types.Prompt]:' 'async def _list_prompts() -> list[types.Prompt]:' \
      --replace-fail '@server.get_prompt()
async def get_prompt(name: str, arguments: dict[str, str] | None) -> types.GetPromptResult:' 'async def _get_prompt(name: str, arguments: dict[str, str] | None) -> types.GetPromptResult:' \
      --replace-fail '        init_opts = server.create_initialization_options()
        await server.run(read_stream, write_stream, init_opts)' '        srv = _build_server()
        init_opts = srv.create_initialization_options()
        await srv.run(read_stream, write_stream, init_opts)'

    cat >> src/prolog_mcp/server.py <<'EOF'


def _build_server() -> Server:
    """Wire the handlers above into an mcp>=2 Server via constructor injection."""

    async def on_list_tools(ctx, params):
        return types.ListToolsResult(tools=await _list_tools())

    async def on_call_tool(ctx, params):
        content = await _call_tool(params.name, dict(params.arguments or {}))
        return types.CallToolResult(content=content)

    async def on_list_prompts(ctx, params):
        return types.ListPromptsResult(prompts=await _list_prompts())

    async def on_get_prompt(ctx, params):
        return await _get_prompt(params.name, dict(params.arguments or {}))

    return Server(
        "prolog-mcp",
        on_list_tools=on_list_tools,
        on_call_tool=on_call_tool,
        on_list_prompts=on_list_prompts,
        on_get_prompt=on_get_prompt,
    )
EOF
  '';

  nativeBuildInputs = [ makeWrapper ];
  nativeCheckInputs = [
    python3Packages.pytestCheckHook
    python3Packages.pytest-asyncio
    swi-prolog
  ];

  preCheck = ''
    export HOME="$TMPDIR/home"
    mkdir -p "$HOME"
    export PATH="${lib.makeBinPath [ swi-prolog ]}:$PATH"
  '';

  # PrologMCP launches `swipl` subprocesses by name. Keep that dependency
  # explicit even when OpenCode is started from a minimal environment.
  postFixup = ''
    wrapProgram "$out/bin/prolog-mcp" \
      --prefix PATH : "${lib.makeBinPath [ swi-prolog ]}"
  '';

  meta = {
    description = "MCP server exposing isolated SWI-Prolog sessions over stdio";
    homepage = "https://github.com/dicelab-rhul/PrologMCP";
    license = lib.licenses.mit;
    mainProgram = "prolog-mcp";
    platforms = lib.platforms.linux;
  };
}
