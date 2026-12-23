-module(ranked_pairs_election).

-export([
    rankings/1,
    winner/1
]).

-include("include/elections.hrl").

-type majority() :: {candidate(), candidate(), pos_integer(), non_neg_integer()}.
-type locked() :: #{candidate() => [candidate()]}.

-spec rankings([ballot(), ...]) -> [candidate_name(), ...].
rankings(Ballots) ->
    Prefs      = pairwise_tally:preferences(Ballots),
    Candidates = maps:keys(Prefs),
    Locked     = locked_majorities(Prefs, Candidates),
    Ranked     = topo_order(Candidates, Locked),
    [ candidate:name(C) || C <- Ranked ].

-spec winner([ballot(), ...]) -> candidate_name().
winner(Ballots) -> hd(rankings(Ballots)).

-spec locked_majorities(preferences(), [candidate()]) -> locked().
locked_majorities(Prefs, Candidates) ->
    Majorities = sorted_majorities(Prefs),
    lists:foldl(
        fun({Winner, Loser, _Votes, _Opposition}, LockedAcc) ->
            case reaches(Loser, Winner, LockedAcc, #{}) of
                true  -> LockedAcc;
                false -> add_edge(Winner, Loser, LockedAcc)
            end
        end,
        empty_graph(Candidates),
        Majorities).

-spec sorted_majorities(preferences()) -> [majority()].
sorted_majorities(Prefs) ->
    Majorities = lists:foldl(
        fun({Winner, OverCounts}, Acc) ->
            collect_majorities(Winner, OverCounts, Prefs, Acc)
        end,
        [],
        maps:to_list(Prefs)),
    lists:sort(fun majority_sorter/2, Majorities).

-spec collect_majorities(candidate(), #{candidate() => non_neg_integer()},
                         preferences(), [majority()]) -> [majority()].
collect_majorities(Winner, OverCounts, Prefs, Acc) ->
    maps:fold(
        fun(Loser, Votes, InnerAcc) ->
            majority_for_pair(Winner, Loser, Votes, Prefs, InnerAcc)
        end,
        Acc,
        OverCounts).

-spec majority_for_pair(candidate(), candidate(), non_neg_integer(),
                        preferences(), [majority()]) -> [majority()].
majority_for_pair(Winner, Loser, Votes, Prefs, Acc) when Winner < Loser ->
    Opposition = maps:get(Winner, maps:get(Loser, Prefs)),
    case Votes > Opposition of
        true  -> [{Winner, Loser, Votes, Opposition} | Acc];
        false ->
            case Opposition > Votes of
                true  -> [{Loser, Winner, Opposition, Votes} | Acc];
                false -> Acc
            end
    end;
majority_for_pair(_Winner, _Loser, _Votes, _Prefs, Acc) -> Acc.

-spec majority_sorter(majority(), majority()) -> boolean().
majority_sorter({W1, L1, V1, O1}, {W2, L2, V2, O2}) ->
    case V1 =:= V2 of
        false -> V1 > V2;
        true  ->
            case O1 =:= O2 of
                false -> O1 < O2;
                true  -> {W1, L1} =< {W2, L2}
            end
    end.

-spec empty_graph([candidate()]) -> locked().
empty_graph(Candidates) ->
    maps:from_list([{C, []} || C <- Candidates]).

-spec add_edge(candidate(), candidate(), locked()) -> locked().
add_edge(Winner, Loser, Locked) ->
    maps:put(Winner, [Loser | maps:get(Winner, Locked)], Locked).

-spec reaches(candidate(), candidate(), locked(), map()) -> boolean().
reaches(Source, Target, Locked, Seen) ->
    case maps:is_key(Source, Seen) of
        true  -> false;
        false ->
            Neighbors = maps:get(Source, Locked),
            lists:member(Target, Neighbors) orelse
                reaches_any(Neighbors, Target, Locked, maps:put(Source, true, Seen))
    end.

-spec reaches_any([candidate()], candidate(), locked(), map()) -> boolean().
reaches_any(Neighbors, Target, Locked, Seen) ->
    lists:any(fun(Neighbor) -> reaches(Neighbor, Target, Locked, Seen) end, Neighbors).

-spec topo_order([candidate()], locked()) -> [candidate()].
topo_order(Candidates, Locked) ->
    topo_order_loop(Candidates, Locked, []).

-spec topo_order_loop([candidate()], locked(), [candidate()]) -> [candidate()].
topo_order_loop([], _Locked, Acc) -> lists:reverse(Acc);
topo_order_loop(Remaining, Locked, Acc) ->
    Sources = [ C || C <- Remaining, not has_incoming(C, Remaining, Locked) ],
    Next = pick_source(Sources, Remaining, Locked),
    topo_order_loop(lists:delete(Next, Remaining), Locked, [Next | Acc]).

-spec has_incoming(candidate(), [candidate()], locked()) -> boolean().
has_incoming(Candidate, Remaining, Locked) ->
    lists:any(
        fun(Other) ->
            Other =/= Candidate andalso
                lists:member(Candidate, maps:get(Other, Locked))
        end,
        Remaining).

-spec pick_source([candidate()], [candidate()], locked()) -> candidate().
pick_source([], Remaining, _Locked) -> hd(lists:sort(Remaining));
pick_source(Sources, Remaining, Locked) ->
    [First | _] = lists:sort(
        fun(A, B) -> source_sorter(A, B, Remaining, Locked) end,
        Sources),
    First.

-spec source_sorter(candidate(), candidate(), [candidate()], locked()) -> boolean().
source_sorter(A, B, Remaining, Locked) ->
    OutA = outgoing_count(A, Remaining, Locked),
    OutB = outgoing_count(B, Remaining, Locked),
    case OutA =:= OutB of
        false -> OutA > OutB;
        true  -> A =< B
    end.

-spec outgoing_count(candidate(), [candidate()], locked()) -> non_neg_integer().
outgoing_count(Candidate, Remaining, Locked) ->
    length([ T || T <- maps:get(Candidate, Locked), lists:member(T, Remaining) ]).
