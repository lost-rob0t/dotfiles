:- module(dotfiles_prolog_style,
    [ style_revision/1,
      style_rule/3,
      style_provenance/4,
      style_finding/6
    ]).

%% Prolog language style pack.
%%
%% Rules are authored policy seeded from the Zarathushtra AGENTS.md style
%% contract; findings are model-free observations over added-line facts
%% emitted by the style gate (obs(prolog, Kind, Path, Line, Text), with
%% Kind in added_line|file_added). New issue classes land here as a
%% style_rule/3 + style_finding/4 pair plus a pin in tests/expert-tests.pl.

style_revision('dotfiles-prolog-style-v1').

style_rule(intents, kb_only, kb_intents).
style_rule(structure, prolog_file_placement, kb_modules_t).

style_provenance(intents,
                 'Zarathushtra AGENTS.md # Intent Resolution & Prolog',
                 authored,
                 'dotfiles-prolog-style-v1').
style_provenance(structure,
                 'Zarathushtra AGENTS.md # Structure Notes',
                 authored,
                 'dotfiles-prolog-style-v1').

%% style_finding(+Obs, -Category, -Key, -Path, -Line, -Preferred)

style_finding(obs(prolog, added_line, Path, Line, Text),
              intents, kb_only, Path, Line,
              'intent knowledge-base facts belong in kb/intents.pl only (AGENTS.md Intent Resolution & Prolog)') :-
    trimmed(Text, T),
    atom_concat('verb_intent(', _, T),
    Path \== 'kb/intents.pl'.

style_finding(obs(prolog, file_added, Path, 0, _),
              structure, prolog_file_placement, Path, 0,
              'Prolog facts live in kb/, logic in modules/, test registries in t/ (AGENTS.md Structure Notes)') :-
    text_atom(Path, PathAtom),
    file_extension(PathAtom, 'pl'),
    \+ allowed_prolog_dir(PathAtom).

%% --- helpers ---------------------------------------------------------------

allowed_prolog_dir(Path) :-
    member(Prefix, ['kb/', 'modules/', 't/', 'android/']),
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
