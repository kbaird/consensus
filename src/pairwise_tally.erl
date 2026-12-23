-module(pairwise_tally).

-export([
    preferences/1
]).

-include("include/elections.hrl").

-spec preferences([ballot(), ...]) -> preferences().
preferences(Ballots) ->
    WithZeroCounts = with_zero_counts(Ballots),
    preferences(Ballots, WithZeroCounts).

-spec preferences(list(), map()) -> preferences().
preferences([],            Acc)   -> Acc;
preferences([Ballot | Bs], AccIn) ->
    Candidates = ballot:candidates(Ballot),
    Acc = add_preferences(Candidates, AccIn),
    preferences(Bs, Acc).

-spec add_preferences([candidate(), ...], map()) -> preferences().
add_preferences([_LastPlaceCand], Acc) -> Acc;

add_preferences([Winner | Rest], AccIn) ->
    Add = fun(Loser, Acc) -> increment_vote_count(Winner, Loser, Acc) end,
    Acc = lists:foldl(Add, AccIn, Rest),
    add_preferences(Rest, Acc).

-spec increment_vote_count(candidate(), candidate(), preferences()) -> preferences().
increment_vote_count(Winner, Loser, PrefsIn) ->
    WithCount   = maps:get(Winner, PrefsIn),
    Count       = maps:get(Loser, WithCount),
    Incremented = maps:put(Loser, Count+1, WithCount),
    maps:put(Winner, Incremented, PrefsIn).

with_zero_counts(Ballots) ->
    UniqueCandidates = lists:usort([ C || B <- Ballots, C <- ballot:candidates(B) ]),
    lists:foldl(fun(Cand, Acc) ->
                    Others = lists:delete(Cand, UniqueCandidates),
                    maps:put(Cand, zero_counts(Others, Acc), Acc)
                end,
                maps:new(),
                UniqueCandidates).

zero_counts([],            Acc) -> Acc;
zero_counts([Next | Rest], Acc) -> zero_counts(Rest, maps:put(Next, 0, Acc)).
