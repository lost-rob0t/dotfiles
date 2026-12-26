% YaCy runtime facts for the local websearch provider.

infra_quirk(websearch_yacy_requires_local_peer, [
    failure_mode(connection_refused, 'websearch defaults to http://127.0.0.1:8090 and reports YaCy unavailable when no peer owns that port'),
    repair_recipe(start_local_peer, 'compile ~/starintel/yacy with JDK 21, then keep startYACY.sh running under the yacy user service'),
    invariant(foreground_service, 'systemd must track the YaCy JVM directly rather than a detached start-script child')]).

yacy_runtime(jdk_requirement, 17, 'startYACY.sh rejects older Java runtimes; the dotfiles service supplies JDK 21 in PATH').
yacy_runtime(default_endpoint, 'http://127.0.0.1:8090', 'websearch-mcp YACY_URL default').
