-module(party_list_election).

%% API exports
-export([
    jefferson_dhondt_rankings/3,
    jefferson_dhondt_rankings/4,
    largest_remainder_rankings/3,
    largest_remainder_rankings/4,
    webster_sainte_lague_rankings/3,
    webster_sainte_lague_mmp_rankings/4
]).

-include("include/elections.hrl").
-include("include/parties.hrl").

-define(STARTING_SEATS, 0).
-define(NO_REMAINDER, -1).

%%====================================================================
%% API functions
%%====================================================================

% Returns {PartyName, ActualSeatsWon, ExactSeats}
-spec jefferson_dhondt_rankings([{party_name(), pos_integer()}, ...], pos_integer(), float()) ->
    [{party_name(), pos_integer(), float()}, ...].
jefferson_dhondt_rankings(Votes, NumberOfSeats, Threshold) ->
    jefferson_dhondt_rankings(Votes, NumberOfSeats, Threshold, #{}).

% Capping a party at MaxSeatsByName models its inability to fill every seat
% it would otherwise win (e.g. too few list candidates); a seat a capped
% party cannot take passes to the next-highest quotient.
% Returns {PartyName, ActualSeatsWon, ExactSeats}
-spec jefferson_dhondt_rankings([{party_name(), pos_integer()}, ...], pos_integer(), float(),
                                #{party_name() => non_neg_integer()}) ->
    [{party_name(), pos_integer(), float()}, ...].
jefferson_dhondt_rankings(Votes, NumberOfSeats, Threshold, MaxSeatsByName) ->
    % https://en.wikipedia.org/wiki/D%27Hondt_method#Allocation
    rankings(jefferson_dhondt, Votes, NumberOfSeats, Threshold, MaxSeatsByName).

% Returns {PartyName, ActualSeatsWon, ExactSeats}
-spec largest_remainder_rankings([{party_name(), pos_integer()}, ...], pos_integer(), float()) ->
    [{party_name(), pos_integer(), float()}, ...].
largest_remainder_rankings(Votes, NumberOfSeats, Threshold) ->
    largest_remainder_rankings(Votes, NumberOfSeats, Threshold, #{}).

% Capping a party at MaxSeatsByName models its inability to fill every seat
% it would otherwise win (e.g. too few list candidates); a seat a capped
% party cannot take passes to the next-largest remainder.
% Returns {PartyName, ActualSeatsWon, ExactSeats}
-spec largest_remainder_rankings([{party_name(), pos_integer()}, ...], pos_integer(), float(),
                                #{party_name() => non_neg_integer()}) ->
    [{party_name(), pos_integer(), float()}, ...].
largest_remainder_rankings(Votes, NumberOfSeats, Threshold, MaxSeatsByName) ->
    % https://en.wikipedia.org/wiki/Largest_remainder_method
    TotalVoteCnt    = lists:sum([ VoteCount || {_PartyName, VoteCount} <- Votes ]),
    MinVoteCnt      = TotalVoteCnt * Threshold,
    Counters        = counters_for_parties_with_enough_votes(Votes, MinVoteCnt),
    EligibleVoteCnt = lists:sum([ VoteCount || {_PartyName, _Seats, VoteCount} <- Counters ]),
    case EligibleVoteCnt of
        0 ->
            [];
        _ ->
            BaseCounters   = [ largest_remainder_counter(Counter, NumberOfSeats, EligibleVoteCnt,
                                                          MaxSeatsByName) || Counter <- Counters ],
            AllocatedSeats = lists:sum([ Seats || {_PartyName, Seats, _, _} <- BaseCounters ]),
            SurplusSeats   = NumberOfSeats - AllocatedSeats,
            Allocated      = allocate_remainder_seats(BaseCounters, SurplusSeats,
                                                      NumberOfSeats, MaxSeatsByName),
            Ranked         = lists:reverse(
                               lists:sort([ {Seats, VoteCount, PartyName} ||
                                            {PartyName, Seats, VoteCount, _} <- Allocated ])),
            final_rankings([ {PartyName, Seats, VoteCount} ||
                             {Seats, VoteCount, PartyName} <- Ranked ],
                           EligibleVoteCnt, NumberOfSeats)
    end.

% Returns {PartyName, ActualSeatsWon, ExactSeats}
-spec webster_sainte_lague_rankings([{party_name(), pos_integer()}, ...], pos_integer(), float()) ->
    [{party_name(), pos_integer(), float()}, ...].
webster_sainte_lague_rankings(Votes, NumberOfSeats, Threshold) ->
    % https://en.wikipedia.org/wiki/Webster/Sainte-Lagu%C3%AB_method#Description_of_the_method
    rankings(webster_sainte_lague, Votes, NumberOfSeats, Threshold, #{}).

% Models the overhang that grows an MMP chamber beyond NumberOfSeats when a
% party wins more electorate seats than its proportional entitlement. Each
% party's total is its Sainte-Lague entitlement or its electorate wins,
% whichever is greater, and list seats make up the difference; a party with no
% entry in ElectorateSeatsByName is treated as having won none.
% Returns {[{PartyName, TotalSeats, ListSeats}, ...], ChamberSize}.
-spec webster_sainte_lague_mmp_rankings([{party_name(), pos_integer()}, ...], pos_integer(),
                                        float(), #{party_name() => non_neg_integer()}) ->
    {[{party_name(), non_neg_integer(), non_neg_integer()}, ...], non_neg_integer()}.
webster_sainte_lague_mmp_rankings(Votes, NumberOfSeats, Threshold, ElectorateSeatsByName) ->
    Entitlements = webster_sainte_lague_rankings(Votes, NumberOfSeats, Threshold),
    Overhang     = [ overhang_row(PartyName, Seats, ElectorateSeatsByName) ||
                     {PartyName, Seats, _ExactSeats} <- Entitlements ],
    Rankings     = lists:sort(fun by_total_seats/2, Overhang),
    ChamberSize  = lists:sum([ TotalSeats || {_PartyName, TotalSeats, _ListSeats} <- Rankings ]),
    {Rankings, ChamberSize}.

%%====================================================================
%% Internal functions
%%====================================================================
append_quotients(Method, Counters) ->
    [
        {PartyName, SeatsSoFar, VoteCnt, quotient(Method, SeatsSoFar, VoteCnt)} ||
        {PartyName, SeatsSoFar, VoteCnt} <- Counters
    ].

by_highest_quotient({_, _, _, Q1}, {_, _, _, Q2}) -> Q1 > Q2.

by_seats_won({_, S1, _}, {_, S2, _}) -> S1 > S2.

by_total_seats({_, T1, _}, {_, T2, _}) -> T1 > T2.

counters_for_parties_with_enough_votes(Votes, MinVoteCnt) ->
    [ {PartyName, ?STARTING_SEATS, VoteCount} ||
      {PartyName, VoteCount} <- Votes, VoteCount >= MinVoteCnt ].

largest_remainder_counter({PartyName, _Seats, VoteCount}, NumberOfSeats, EligibleVoteCnt,
                          MaxSeatsByName) ->
    ScaledVotes = VoteCount * NumberOfSeats,
    WholeSeats  = min(ScaledVotes div EligibleVoteCnt,
                      seats_cap(PartyName, NumberOfSeats, MaxSeatsByName)),
    Remainder   = ScaledVotes rem EligibleVoteCnt,
    {PartyName, WholeSeats, VoteCount, Remainder}.

allocate_remainder_seats(Counters, 0, _NumberOfSeats, _MaxSeatsByName) ->
    Counters;
allocate_remainder_seats(Counters, SurplusSeats, NumberOfSeats, MaxSeatsByName) ->
    SeatsByName = maps:from_list([ {PartyName, Seats} ||
                                   {PartyName, Seats, _, _} <- Counters ]),
    ByRemainder = lists:reverse(
                    lists:sort([ {Remainder, VoteCount, PartyName} ||
                                 {PartyName, _, VoteCount, Remainder} <- Counters ])),
    case next_remainder_winner(ByRemainder, SeatsByName, NumberOfSeats, MaxSeatsByName) of
        none ->
            Counters;
        PartyName ->
            Updated = [ increment_largest_remainder_seats(PartyName, Counter) ||
                        Counter <- Counters ],
            allocate_remainder_seats(Updated, SurplusSeats - 1, NumberOfSeats, MaxSeatsByName)
    end.

next_remainder_winner([], _SeatsByName, _NumberOfSeats, _MaxSeatsByName) ->
    none;
next_remainder_winner([{_Remainder, _VoteCount, PartyName} | Rest], SeatsByName,
                      NumberOfSeats, MaxSeatsByName) ->
    case maps:get(PartyName, SeatsByName) < seats_cap(PartyName, NumberOfSeats, MaxSeatsByName) of
        true  -> PartyName;
        false -> next_remainder_winner(Rest, SeatsByName, NumberOfSeats, MaxSeatsByName)
    end.

increment_largest_remainder_seats(PartyName, {PartyName, Seats, VoteCount, _Remainder}) ->
    {PartyName, Seats + 1, VoteCount, ?NO_REMAINDER};
increment_largest_remainder_seats(_OtherPartyName, Counter) ->
    Counter.

overhang_row(PartyName, Entitlement, ElectorateSeatsByName) ->
    ElectorateSeats = maps:get(PartyName, ElectorateSeatsByName, 0),
    TotalSeats      = max(Entitlement, ElectorateSeats),
    {PartyName, TotalSeats, TotalSeats - ElectorateSeats}.

quotient(jefferson_dhondt, SeatsSoFar, VoteCount) ->
    Denominator = SeatsSoFar + 1,
    VoteCount / Denominator;

quotient(webster_sainte_lague, SeatsSoFar, VoteCount) ->
    Denominator = SeatsSoFar * 2 + 1,
    VoteCount / Denominator.

rankings(Method, Votes, NumberOfSeatsToFill, Threshold, MaxSeatsByName) ->
    TotalVoteCnt = lists:sum([ VoteCount || {_PartyName, VoteCount} <- Votes ]),
    MinVoteCnt   = TotalVoteCnt * Threshold,
    Counters     = counters_for_parties_with_enough_votes(Votes, MinVoteCnt),
    tabulate(Method, Counters, TotalVoteCnt, NumberOfSeatsToFill, ?STARTING_SEATS, MaxSeatsByName).

% Exact seats before rounding, truncated to two decimal places
exact_seats(Votes, TotalVotes, SeatsFilled) ->
    trunc(Votes * SeatsFilled * 100.0 / TotalVotes) / 100.0.

final_rankings(Counters, TotalVoteCnt, TotalSeats) ->
    [ {PartyName, Seats, exact_seats(VoteCount, TotalVoteCnt, TotalSeats)} ||
      {PartyName, Seats, VoteCount} <- Counters ].

seats_cap(PartyName, TotalSeats, MaxSeatsByName) ->
    maps:get(PartyName, MaxSeatsByName, TotalSeats).

increment_counter(PartyName, {PartyName, SeatsSoFar, VoteCount, Quotient}) ->
    {PartyName, SeatsSoFar + 1, VoteCount, Quotient};
increment_counter(_OtherPartyName, Counter) ->
    Counter.

tabulate(_Method, Counters, TotalVoteCnt, TotalSeats, TotalSeats, _MaxSeatsByName) ->
    Sorted = lists:sort(fun by_seats_won/2, Counters),
    final_rankings(Sorted, TotalVoteCnt, TotalSeats);

tabulate(Method, Counters, TotalVoteCnt, TotalSeats, SeatsFilled, MaxSeatsByName)
        when SeatsFilled < TotalSeats ->
    CountersWithQ = append_quotients(Method, Counters),
    SortedWithQ   = lists:sort(fun by_highest_quotient/2, CountersWithQ),
    EligibleWithQ = [ Counter || Counter = {PtyName, SeatsSoFar, _, _} <- SortedWithQ,
                                 SeatsSoFar < seats_cap(PtyName, TotalSeats, MaxSeatsByName) ],
    case EligibleWithQ of
        [] ->
            tabulate(Method, Counters, TotalVoteCnt, TotalSeats, TotalSeats, MaxSeatsByName);
        [ {WinPN, _, _, _} | _ ] ->
            IncrementedCounters = [ increment_counter(WinPN, Counter) || Counter <- SortedWithQ ],
            CountersWithoutQ    = [ {PN, S, VC} || {PN, S, VC, _Q} <- IncrementedCounters ],
            tabulate(Method, CountersWithoutQ, TotalVoteCnt, TotalSeats,
                     SeatsFilled+1, MaxSeatsByName)
    end.
