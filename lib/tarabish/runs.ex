defmodule Tarabish.Runs do
  @moduledoc """
  Module for handling runs (sequences of cards) in Tarabish.
  """

  alias Tarabish.Card

  @type run_type :: :none | :twenty | :fifty
  @type best_run :: %{
          type: run_type(),
          high: integer(),
          trump: boolean()
        }
  @type run_record :: %{
          best_run: best_run(),
          score: integer(),
          to_show: list(Card.t()),
          called: boolean(),
          bella: boolean()
        }

  # Convert rank atoms to numbers for comparison
  defp rank_to_number(:ace), do: 14
  defp rank_to_number(:king), do: 13
  defp rank_to_number(:queen), do: 12
  defp rank_to_number(:jack), do: 11
  defp rank_to_number(n) when is_integer(n), do: n

  @doc """
  Creates a new runs map for each player's hand.
  """
  def new(hands, trump_suit) do
    hands
    |> Enum.with_index()
    |> Enum.reduce(%{}, fn {hand, seat}, acc ->
      Map.put(acc, seat, new_run_record(hand, trump_suit))
    end)
  end

  @doc """
  Calls a run for a player.
  """
  def call_run(runs, seat) do
    record = Map.fetch!(runs, seat)

    case call_run_record(record) do
      {:error, _reason} = error ->
        {error, runs}

      {type, record1} ->
        {type, Map.put(runs, seat, record1)}
    end
  end

  defp call_run_record(%{called: true}), do: {:error, :already_called}

  defp call_run_record(%{best_run: %{type: :none}}), do: {:error, :no_run}

  defp call_run_record(%{best_run: %{type: type}} = record) do
    {type, %{record | called: true}}
  end

  @doc """
  Shows a run for a player compared to other players.
  """
  def show_run(runs, seat, after_seats) do
    record = Map.fetch!(runs, seat)
    other_records = Enum.map(after_seats, &{&1, Map.fetch!(runs, &1)})
    reply = show_run_record(record, other_records)
    {reply, runs}
  end

  defp show_run_record(%{best_run: %{type: :none}}, _other), do: {:error, :no_run}

  defp show_run_record(%{called: false}, _other), do: {:error, :didnt_call}

  # No one to left that could be better
  defp show_run_record(
         %{best_run: %{type: type, high: _high}, score: score, to_show: cards},
         []
       ) do
    {type, cards, score}
  end

  # TODO: this is broken in edge cases where everyone has a run. Fix.
  defp show_run_record(
         %{best_run: best} = record,
         [{o_seat, %{best_run: best_other}} | rest]
       ) do
    case compare_best(best_other, best) do
      :worse -> show_run_record(record, rest)
      :better -> {:better, best.type, best.high, best.trump, o_seat}
      :equal -> {:equal, best.type, best.high, best.trump, o_seat}
    end
  end

  @doc """
  Checks if a player has bella (king and queen of trump).
  """
  def has_bella(runs, seat) do
    record = Map.fetch!(runs, seat)
    record.bella == true
  end

  # Same, both non-trump
  defp compare_best(
         %{type: type, high: high, trump: false},
         %{type: type, high: high, trump: false}
       ) do
    :equal
  end

  # Same type, one trump
  defp compare_best(%{type: type, high: high, trump: trump}, %{type: type, high: high}) do
    case trump do
      true -> :better
      false -> :worse
    end
  end

  # Same type, higher card
  defp compare_best(%{type: type, high: high}, %{type: type, high: high2}) do
    case high > high2 do
      true -> :better
      false -> :worse
    end
  end

  # Different type - same type handled above
  defp compare_best(%{type: :fifty}, _other), do: :better
  defp compare_best(_other, %{type: :fifty}), do: :worse
  defp compare_best(%{type: :twenty}, _other), do: :better
  defp compare_best(_other, %{type: :twenty}), do: :worse

  defp bella_in_hand([], _trump, 2), do: true
  defp bella_in_hand([], _trump, _other), do: false

  defp bella_in_hand([%Card{suit: trump, rank: :king} | rest], trump, count) do
    bella_in_hand(rest, trump, count + 1)
  end

  defp bella_in_hand([%Card{suit: trump, rank: :queen} | rest], trump, count) do
    bella_in_hand(rest, trump, count + 1)
  end

  defp bella_in_hand([_card | rest], trump, count) do
    bella_in_hand(rest, trump, count)
  end

  defp bella_in_hand(cards, trump) do
    bella_in_hand(cards, trump, 0)
  end

  defp new_run_record(cards, trump_suit) do
    sorted_cards = sort_cards_by_value(cards)
    cards_by_suit = split_by_suit(sorted_cards)
    split_by_runs = split_runs_by_suits(cards_by_suit)

    sort_by_size = sort_runs(split_by_runs, trump_suit)
    cards_to_show = List.flatten(sort_by_size)
    score = score_runs(split_by_runs)
    best_run = make_best(sort_by_size, trump_suit)
    bella = bella_in_hand(cards, trump_suit)

    # TODO: look for bella in CardsToShow to see if you can count early
    %{
      best_run: best_run,
      score: score,
      to_show: cards_to_show,
      called: false,
      bella: bella
    }
  end

  defp split_runs_by_suits(cards_by_suit) do
    cards_by_suit
    |> Enum.map(&split_runs/1)
    |> Enum.concat()
  end

  # This sorts top to bottom by values to make run finding easier
  defp sort_cards_by_value2(%Card{suit: suit, rank: r1}, %Card{suit: suit, rank: r2}) do
    not (rank_to_number(r1) <= rank_to_number(r2))
  end

  defp sort_cards_by_value2(%Card{suit: suit1}, %Card{suit: suit2}) do
    suit1 < suit2
  end

  defp sort_cards_by_value(cards) do
    Enum.sort(cards, &sort_cards_by_value2/2)
  end

  defp sort_runs([], [], _trump), do: false

  defp sort_runs(run1, run2, _trump) when length(run1) != length(run2) do
    not (length(run1) <= length(run2))
  end

  defp sort_runs([%Card{rank: r1} | _], [%Card{rank: r2} | _], _trump) when r1 != r2 do
    not (rank_to_number(r1) <= rank_to_number(r2))
  end

  defp sort_runs(_run1, [%Card{suit: s1} | _], trump) do
    not (s1 == trump)
  end

  defp sort_runs(runs, trump) do
    Enum.sort(runs, &sort_runs(&1, &2, trump))
  end

  defp make_best([], _trump) do
    %{type: :none, high: 0, trump: false}
  end

  defp make_best([[%Card{rank: r1, suit: s1} | _] = run | _], trump)
       when length(run) == 4 do
    %{type: :fifty, high: rank_to_number(r1), trump: s1 == trump}
  end

  defp make_best([[%Card{rank: r1, suit: s1} | _] | _], trump) do
    %{type: :twenty, high: rank_to_number(r1), trump: s1 == trump}
  end

  defp score_runs([], score), do: score

  defp score_runs([run | rest], score) when length(run) == 4 do
    score_runs(rest, score + 50)
  end

  defp score_runs([_run | rest], score) do
    score_runs(rest, score + 20)
  end

  defp score_runs(runs) do
    score_runs(runs, 0)
  end

  defp split_by_suit([], cards, _suit, lists) do
    Enum.reverse([Enum.reverse(cards) | lists])
  end

  defp split_by_suit([%Card{suit: suit} = card | rest], cards, suit, lists) do
    split_by_suit(rest, [card | cards], suit, lists)
  end

  defp split_by_suit([card | rest], cards, _suit, lists) do
    split_by_suit(rest, [card], card.suit, [Enum.reverse(cards) | lists])
  end

  # Stable split to keep sorted
  defp split_by_suit([card | rest]) do
    split_by_suit(rest, [card], card.suit, [])
  end

  defp split_by_suit([]), do: []

  # Split them into 4's and 3's:
  # Count last run:
  defp split_runs([], this_run, runs) when length(this_run) > 2 do
    Enum.reverse([Enum.reverse(this_run) | runs])
  end

  defp split_runs([], _this_run, runs) do
    Enum.reverse(runs)
  end

  # Have 4
  defp split_runs([card | rest], this_run, runs) when length(this_run) == 4 do
    split_runs(rest, [card], [Enum.reverse(this_run) | runs])
  end

  defp split_runs(
         [%Card{rank: value1} = card | rest],
         [%Card{rank: value2} | _rest2] = this_run,
         runs
       ) do
    if rank_to_number(value1) == rank_to_number(value2) - 1 do
      split_runs(rest, [card | this_run], runs)
    else
      split_runs([card | rest], [], [Enum.reverse(this_run) | runs])
    end
  end

  defp split_runs([card | rest], [], runs) do
    split_runs(rest, [card], runs)
  end

  defp split_runs([card | rest], this_run, runs) when length(this_run) == 3 do
    split_runs(rest, [card], [Enum.reverse(this_run) | runs])
  end

  defp split_runs([card | rest], _this_run, runs) do
    split_runs(rest, [card], runs)
  end

  defp split_runs([]), do: []

  defp split_runs([card | rest]) do
    split_runs(rest, [card], [])
  end
end
