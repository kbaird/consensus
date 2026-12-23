-module(schulze_election).

-export([
    rankings/1,
    winner/1
]).

-include("include/elections.hrl").

-spec rankings([ballot(), ...]) -> [candidate_name(), ...].
rankings(Ballots) ->
    Prefs  = pairwise_tally:preferences(Ballots),
    Ranked = candidate:schulze_rank(Prefs),
    [ candidate:name(C) || C <- Ranked ].

-spec winner([ballot(), ...]) -> candidate_name().
winner(Ballots) -> hd(rankings(Ballots)).
