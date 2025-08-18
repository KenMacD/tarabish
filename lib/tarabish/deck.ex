defmodule Tarabish.Deck do
  @moduledoc """
  Deck module for Tarabish card game.
  """

  alias Tarabish.Card

  @doc """
  Creates a new deck of cards.
  """
  def new do
    values = [6, 7, 8, 9, 10, :jack, :queen, :king, :ace]
    suits = [:clubs, :diamonds, :hearts, :spades]

    for rank <- values, suit <- suits do
      %Card{rank: rank, suit: suit}
    end
  end

  @doc """
  Shuffles a deck of cards using Fisher-Yates algorithm.
  """
  def shuffle(cards) do
    # Determine the log n portion then randomize the list
    rounds = round(:math.log(length(cards)) + 0.5)
    randomize(rounds, cards)
  end

  defp randomize(1, list), do: randomize(list)

  defp randomize(rounds, list) when rounds > 1 do
    1..(rounds - 1)
    |> Enum.reduce(randomize(list), fn _i, acc -> randomize(acc) end)
  end

  defp randomize(list) do
    list
    |> Enum.map(&{:rand.uniform(), &1})
    |> Enum.sort_by(&elem(&1, 0))
    |> Enum.map(&elem(&1, 1))
  end

  @doc """
  Ranks cards for trump ordering.
  """
  def trump_rank(:jack), do: 20
  def trump_rank(9), do: 19
  def trump_rank(:ace), do: 18
  def trump_rank(10), do: 17
  def trump_rank(other), do: rank_to_number(other)

  # Convert rank atoms to numbers for comparison
  defp rank_to_number(:king), do: 13
  defp rank_to_number(:queen), do: 12
  defp rank_to_number(:jack), do: 11
  defp rank_to_number(:ace), do: 14
  defp rank_to_number(n) when is_integer(n), do: n

  @doc """
  Finds the highest card(s) in a list of cards.
  Returns a list of indices of the winning cards.
  """
  def high_card(cards) when is_list(cards) do
    ranked_values = Enum.map(cards, &trump_rank(&1.rank))
    [first | rest] = ranked_values
    high_card(rest, first, [0], 1)
  end

  defp high_card([], _highest, winners, _position) do
    Enum.reverse(winners)
  end

  defp high_card([value | rest], max, winners, position) when value == max do
    high_card(rest, max, [position | winners], position + 1)
  end

  defp high_card([value | rest], max, _old_winners, position) when value > max do
    high_card(rest, value, [position], position + 1)
  end

  defp high_card([_value | rest], max, winners, position) do
    high_card(rest, max, winners, position + 1)
  end

  @doc """
  Scores a list of cards given the trump suit.
  """
  def score_cards(cards, trump) do
    scorer_fn = scorer(trump)
    Enum.reduce(cards, 0, fn card, sum -> scorer_fn.(card) + sum end)
  end

  @doc """
  Returns a scoring function for the given trump suit.
  """
  def scorer(trump) do
    fn card ->
      case card.suit == trump do
        true -> score_trump(card.rank)
        false -> score_nontrump(card.rank)
      end
    end
  end

  @doc """
  Scores a trump card by rank.
  """
  def score_trump(:jack), do: 20
  def score_trump(9), do: 14
  def score_trump(other_value), do: score_nontrump(other_value)

  @doc """
  Scores a non-trump card by rank.
  """
  def score_nontrump(:ace), do: 11
  def score_nontrump(10), do: 10
  def score_nontrump(:king), do: 4
  def score_nontrump(:queen), do: 3
  def score_nontrump(:jack), do: 2
  def score_nontrump(_other), do: 0

  @doc """
  Compares two non-trump card values to determine which is higher.
  """
  def nontrump_higher(:ace, _value), do: true
  def nontrump_higher(_value, :ace), do: false
  def nontrump_higher(10, _value), do: true
  def nontrump_higher(_value, 10), do: false
  def nontrump_higher(value1, value2) when value1 > value2, do: true
  def nontrump_higher(_value1, _value2), do: false

  @doc """
  Compares two trump card values to determine which is higher.
  """
  def trump_higher(:jack, _value), do: true
  def trump_higher(_value, :jack), do: false
  def trump_higher(9, _value), do: true
  def trump_higher(_value, 9), do: false
  def trump_higher(value1, value2), do: nontrump_higher(value1, value2)
end
