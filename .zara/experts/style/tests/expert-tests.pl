:- use_module(library(plunit)).
:- use_module('../kb/expert').

:- begin_tests(style_expert).

test(identity_and_zero_model_policy_are_exact) :-
    expert_id('zara:expert/style'),
    source_owner('lost-rob0t/dotfiles#292'),
    upstream_contract('lost-rob0t/prolog-rlm#504'),
    provider_policy(disabled),
    max_model_calls(0),
    model_calls(0).

test(nix_rules_are_closed_project_scoped_upstream_rule_dicts) :-
    style_rules('workspace:dotfiles', 17, nix, Rules),
    Rules \== [],
    forall(member(Rule, Rules),
           ( is_dict(Rule, style_rule),
             dict_keys(Rule, Keys),
             Keys == [autofix,check,id,language,overrides,preferred,project_generation,project_id,provenance,revision,scope],
             Rule.project_id == 'workspace:dotfiles',
             Rule.project_generation == 17,
             Rule.autofix == none,
             Rule.overrides == []
           )),
    member(ProjectRuntime, Rules),
    ProjectRuntime.scope == project_global,
    ProjectRuntime.language == any,
    ProjectRuntime.check == 'expert_runtime.hidden_model_fallback',
    ProjectRuntime.preferred == false,
    member(NixFormatter, Rules),
    NixFormatter.scope == project_language,
    NixFormatter.language == nix,
    NixFormatter.check == 'formatting.formatter',
    NixFormatter.preferred == 'nixfmt-rfc-style'.

test(bash_rules_preserve_canonical_language_revision_and_provenance) :-
    style_rules('workspace:dotfiles', 9, bash, Rules),
    member(Rule, Rules),
    Rule.scope == project_language,
    Rule.language == bash,
    Rule.revision == 'dotfiles-bash-style-v2',
    Rule.provenance.source == '.zara/experts/bash/kb/expert.pl',
    Rule.provenance.kind == canonical_expert.

test(python_rules_are_closed_language_scoped_dicts_with_authored_provenance) :-
    style_rules('workspace:zarathushtra', 3, python, Rules),
    length(Rules, 10),
    findall(LangRule,
            (member(Rule, Rules), Rule.language == python, LangRule = Rule),
            PythonRules),
    length(PythonRules, 6),
    forall(member(Rule, Rules),
           ( is_dict(Rule, style_rule),
             dict_keys(Rule, Keys),
             Keys == [autofix,check,id,language,overrides,preferred,project_generation,project_id,provenance,revision,scope],
             Rule.project_id == 'workspace:zarathushtra',
             Rule.project_generation == 3,
             Rule.autofix == none,
             Rule.overrides == []
           )),
    forall(member(Rule, PythonRules),
           ( Rule.language == python,
             Rule.scope == project_language,
             Rule.revision == 'dotfiles-python-style-v1',
             Rule.provenance.kind == authored
           )),
    member(InlineComments, PythonRules),
    InlineComments.check == 'comments.inline',
    InlineComments.preferred == false,
    member(RawPyswip, PythonRules),
    RawPyswip.check == 'prolog_access.raw_pyswip_import',
    RawPyswip.preferred == false.

test(prolog_rules_are_closed_language_scoped_dicts_with_authored_provenance) :-
    style_rules('workspace:zarathushtra', 3, prolog, Rules),
    length(Rules, 6),
    findall(LangRule,
            (member(Rule, Rules), Rule.language == prolog, LangRule = Rule),
            PrologRules),
    length(PrologRules, 2),
    forall(member(Rule, PrologRules),
           ( Rule.language == prolog,
             Rule.scope == project_language,
             Rule.revision == 'dotfiles-prolog-style-v1',
             Rule.provenance.kind == authored
           )),
    member(KbOnly, PrologRules),
    KbOnly.check == 'intents.kb_only'.

test(rule_ids_are_unique) :-
    forall(member(Language, [nix, bash, python, prolog]),
           ( style_rules('workspace:dotfiles', 1, Language, Rules),
             findall(Id, (member(Rule, Rules), Id = Rule.id), Ids),
             sort(Ids, Unique),
             same_length(Ids, Unique) )).

%% style_findings/4: the mechanical gate surface. Observations are
%% obs(Language, Kind, Path, Line, Text) terms emitted by the git hook.

test(python_inline_comment_fires) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(python, added_line, 'zara/wake.py', 42, 'x = 1  # fast path'),
                   Finding),
    Finding.id == 'dotfiles.python.comments.inline',
    Finding.path == 'zara/wake.py',
    Finding.line == 42,
    Finding.revision == 'dotfiles-python-style-v1'.

test(python_hash_inside_string_does_not_fire) :-
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, added_line, 'zara/wake.py', 7,
                          'label = "# deny"'),
                      _).

test(python_tool_directives_are_exempt) :-
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, added_line, 'zara/wake.py', 8,
                          'x = f(y)  # type: ignore[name-defined]'),
                      _),
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, added_line, 'zara/wake.py', 9,
                          'x = f(y)  # noqa: E501'),
                      _).

test(python_shebang_is_exempt) :-
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, added_line, 'scripts/tool.py', 1,
                          '#!/usr/bin/env python'),
                      _).

test(python_clean_line_does_not_fire) :-
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, added_line, 'zara/wake.py', 10,
                          'logger.info("wake accepted")'),
                      _).

test(python_bare_except_fires) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(python, added_line, 'zara/wake.py', 30, 'except:'),
                   Finding),
    Finding.check == 'errors.bare_except'.

test(python_specific_except_does_not_fire) :-
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, added_line, 'zara/wake.py', 31,
                          'except (KeyError, TimeoutError):'),
                      _).

test(python_global_statement_fires) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(python, added_line, 'zara/wake.py', 12,
                       '    global _active_session'),
                   Finding),
    Finding.check == 'state.global_statement'.

test(python_star_import_fires) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(python, added_line, 'zara/wake.py', 5,
                       'from zara.config import *'),
                   Finding),
    Finding.check == 'imports.star_import'.

test(python_raw_pyswip_outside_engine_fires) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(python, added_line, 'zara/wake.py', 6,
                       'from pyswip import Prolog'),
                   Finding),
    Finding.check == 'prolog_access.raw_pyswip_import',
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, added_line, 'zara/prolog_engine.py', 6,
                          'from pyswip import Prolog'),
                      _).

test(python_runtime_file_outside_owned_dirs_fires) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(python, file_added, 'rogue.py', 0, ''),
                   Finding),
    Finding.check == 'structure.runtime_file_placement',
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, file_added, 'zara/agent/new_module.py', 0, ''),
                      _),
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, file_added, 't/test_new_module.py', 0, ''),
                      _),
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(python, file_added, 'scripts/helper.py', 0, ''),
                      _).

test(prolog_verb_intent_outside_kb_intents_fires) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(prolog, added_line, 'modules/greet.pl', 7,
                       'verb_intent(hi, greet, 0).'),
                   Finding),
    Finding.check == 'intents.kb_only',
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(prolog, added_line, 'kb/intents.pl', 24,
                          'verb_intent(hi, greet, 0).'),
                      _).

test(prolog_file_added_outside_owned_dirs_fires) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(prolog, file_added, 'scratch.pl', 0, ''),
                   Finding),
    Finding.check == 'structure.prolog_file_placement',
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(prolog, file_added, 'modules/new_logic.pl', 0, ''),
                      _),
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(prolog, file_added, 'kb/new_facts.pl', 0, ''),
                      _),
    \+ style_findings('workspace:zarathushtra', 1,
                      obs(prolog, file_added, 't/new_registry.pl', 0, ''),
                      _).

test(bash_unquoted_expansion_in_destructive_command_fires) :-
    style_findings('workspace:dotfiles', 1,
                   obs(bash, added_line, 'scripts/cleanup.sh', 3,
                       'rm -rf "$BUILD"/$UNSAFE_DIR'),
                   Finding),
    Finding.check == 'safety.destructive_path_expansion_quoting',
    \+ style_findings('workspace:dotfiles', 1,
                      obs(bash, added_line, 'scripts/cleanup.sh', 4,
                          'rm -rf "$BUILD_DIR"'),
                      _).

test(nix_has_no_mechanical_findings_yet) :-
    \+ style_findings('workspace:dotfiles', 1,
                      obs(nix, added_line, 'flake.nix', 5, 'x = 1;'),
                      _).

test(unsupported_language_yields_no_findings) :-
    \+ style_findings('workspace:dotfiles', 1,
                      obs(fortran, added_line, 'x.f90', 1, 'implicit none'),
                      _).

test(finding_dicts_are_closed) :-
    style_findings('workspace:zarathushtra', 1,
                   obs(python, added_line, 'zara/wake.py', 42, 'x = 1  # fast'),
                   Finding),
    dict_keys(Finding, Keys),
    Keys == [check,id,language,line,path,preferred,revision].

test(unsupported_language_fails_closed, [fail]) :-
    style_rules('workspace:dotfiles', 1, fortran, _).

test(invalid_project_generation_fails_closed, [fail]) :-
    style_rules('workspace:dotfiles', -1, nix, _).

test(empty_project_identity_fails_closed, [fail]) :-
    style_rules('', 1, nix, _).

test(findings_fail_closed_on_invalid_generation, [fail]) :-
    style_findings('workspace:zarathushtra', -1,
                   obs(python, added_line, 'zara/wake.py', 1, 'x = 1  # no'),
                   _).

test(findings_fail_closed_on_empty_project, [fail]) :-
    style_findings('', 1,
                   obs(python, added_line, 'zara/wake.py', 1, 'x = 1  # no'),
                   _).

:- end_tests(style_expert).

:- initialization(main, main).
main :- (run_tests -> halt(0) ; halt(1)).
