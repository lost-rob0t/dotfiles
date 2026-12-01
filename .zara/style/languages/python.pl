:- module(dotfiles_python_style,
    [ style_revision/1,
      style_rule/3,
      style_provenance/4,
      style_finding/6
    ]).

%% Python language style pack.
%%
%% Rules are authored policy seeded from the Zarathushtra AGENTS.md style
%% contract; findings are model-free observations over added-line facts
%% emitted by the style gate (obs(python, Kind, Path, Line, Text), with
%% Kind in added_line|file_added). New issue classes land here as a
%% style_rule/3 + style_finding/4 pair plus a pin in tests/expert-tests.pl.

style_revision('dotfiles-python-style-v1').

style_rule(comments, inline, false).
style_rule(errors, bare_except, false).
style_rule(state, global_statement, false).
style_rule(imports, star_import, false).
style_rule(prolog_access, raw_pyswip_import, false).
style_rule(structure, runtime_file_placement, zara_layout).

style_provenance(comments,
                 'Zarathushtra AGENTS.md # Python Style',
                 authored,
                 'dotfiles-python-style-v1').
style_provenance(errors,
                 'Zarathushtra AGENTS.md # Error Handling',
                 authored,
                 'dotfiles-python-style-v1').
style_provenance(state,
                 'Zarathushtra AGENTS.md # Python Style',
                 authored,
                 'dotfiles-python-style-v1').
style_provenance(imports,
                 'Zarathushtra AGENTS.md # Python Style',
                 authored,
                 'dotfiles-python-style-v1').
style_provenance(prolog_access,
                 'Zarathushtra AGENTS.md # Intent Resolution & Prolog',
                 authored,
                 'dotfiles-python-style-v1').
style_provenance(structure,
                 'Zarathushtra AGENTS.md # Structure Notes',
                 authored,
                 'dotfiles-python-style-v1').

%% style_finding(+Obs, -Category, -Key, -Path, -Line, -Preferred)

style_finding(obs(python, added_line, Path, Line, Text),
              comments, inline, Path, Line,
              'no inline comments; put the note on its own line above the code (AGENTS.md Python Style)') :-
    python_inline_comment(Text).

style_finding(obs(python, added_line, Path, Line, Text),
              errors, bare_except, Path, Line,
              'catch a specific exception type; bare except silently swallows failures (AGENTS.md Error Handling)') :-
    trimmed(Text, T),
    bare_except_clause(T).

style_finding(obs(python, added_line, Path, Line, Text),
              state, global_statement, Path, Line,
              'avoid global state; pass state explicitly or scope it to a class (AGENTS.md Python Style)') :-
    trimmed(Text, T),
    atom_concat('global ', _, T).

style_finding(obs(python, added_line, Path, Line, Text),
              imports, star_import, Path, Line,
              'import the names you use; star imports hide the API surface (AGENTS.md Python Style)') :-
    trimmed(Text, T),
    star_import(T).

style_finding(obs(python, added_line, Path, Line, Text),
              prolog_access, raw_pyswip_import, Path, Line,
              'route all Prolog access through zara/prolog_engine.py; do not import pyswip directly (AGENTS.md Intent Resolution & Prolog)') :-
    trimmed(Text, T),
    pyswip_import(T),
    Path \== 'zara/prolog_engine.py'.

style_finding(obs(python, file_added, Path, 0, _),
              structure, runtime_file_placement, Path, 0,
              'runtime modules live in zara/, tests in t/, helpers in scripts/ (AGENTS.md Structure Notes)') :-
    text_atom(Path, PathAtom),
    file_extension(PathAtom, 'py'),
    \+ allowed_python_dir(PathAtom).

%% --- helpers ---------------------------------------------------------------

python_inline_comment(Text) :-
    text_atom(Text, Atom),
    atom_codes(Atom, Codes),
    comment_tail(Codes, TailCodes),
    TailCodes \== [],
    \+ exempt_comment(TailCodes).

%% comment_tail(+Codes, -TailCodes): codes after the first '#' outside
%% single/double quotes. Heuristic: quote parity scanning (no AST).
comment_tail([], _, []).
comment_tail([34 | Rest], none, Out) :- !,
    comment_tail(Rest, double, Out).
comment_tail([34 | Rest], double, Out) :- !,
    comment_tail(Rest, none, Out).
comment_tail([39 | Rest], none, Out) :- !,
    comment_tail(Rest, single, Out).
comment_tail([39 | Rest], single, Out) :- !,
    comment_tail(Rest, none, Out).
comment_tail([92, _ | Rest], Quote, Out) :- Quote \== none, !,
    comment_tail(Rest, Quote, Out).
comment_tail([35 | Rest], none, Out) :- !,
    Out = Rest.
comment_tail([_ | Rest], Quote, Out) :-
    comment_tail(Rest, Quote, Out).

comment_tail(Codes, Out) :-
    comment_tail(Codes, none, Out).

exempt_comment(TailCodes) :-
    atom_codes(Raw, TailCodes),
    trimmed(Raw, T),
    (   sub_atom(T, 0, 1, _, '!')
    ;   sub_atom(T, 0, 5, _, 'type:')
    ;   sub_atom(T, 0, 4, _, 'noqa')
    ;   sub_atom(T, 0, 7, _, 'pragma:')
    ).

bare_except_clause(T) :-
    atom_concat('except:', Rest, T),
    (   Rest == ''
    ;   sub_atom(Rest, 0, 1, _, ' ')
    ).

star_import(T) :-
    atom_concat('import ', Rest, T),
    sub_atom(Rest, _, _, _, '*').
star_import(T) :-
    atom_concat('from ', Rest, T),
    sub_atom(Rest, _, _, _, 'import'),
    sub_atom(Rest, _, _, _, '*').

pyswip_import(T) :-
    import_prefix(T, 'pyswip').
pyswip_import(T) :-
    from_prefix(T, 'pyswip').

import_prefix(T, Module) :-
    format(atom(Prefix), 'import ~a', [Module]),
    atom_concat(Prefix, Rest, T),
    boundary(Rest).
from_prefix(T, Module) :-
    format(atom(Prefix), 'from ~a', [Module]),
    atom_concat(Prefix, Rest, T),
    boundary(Rest).

boundary('').
boundary(Rest) :-
    sub_atom(Rest, 0, 1, _, ' ').
boundary(Rest) :-
    sub_atom(Rest, 0, 1, _, '.').

allowed_python_dir(Path) :-
    member(Prefix, ['zara/', 't/', 'scripts/', 'android/', 'browser-addon/']),
    atom_concat(Prefix, _, Path).

file_extension(Path, Ext) :-
    split_string(Path, ".", "", Parts),
    Parts = [_, _|_],
    last(Parts, Last),
    atom_string(Ext, Last).

text_atom(Text, Atom) :-
    atom_string(Atom, Text).

trimmed(Text, TrimmedAtom) :-
    text_atom(Text, A),
    atom_codes(A, Codes),
    skip_space(Codes, HeadTrimmed),
    reverse(HeadTrimmed, Reversed),
    skip_space(Reversed, TailTrimmed),
    reverse(TailTrimmed, TrimmedCodes),
    atom_codes(TrimmedAtom, TrimmedCodes).

skip_space([Code | Rest], Out) :- space(Code), !,
    skip_space(Rest, Out).
skip_space(Codes, Codes).

space(32).
space(9).
