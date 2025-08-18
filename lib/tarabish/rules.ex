defmodule Tarabish.Rules do
  @moduledoc """
  Game rules module for Tarabish card game.
  """

  alias Tarabish.Card
  alias Tarabish.Deck

  @doc """
  Determines if a card play is valid given the game state.
  """
  def valid_play(card, hand, :none, _trump_suit, _high_trump_value) do
    # When nothing led you can play anything
    card in hand
  end

  def valid_play(card, hand, led, trump_suit, high_trump_value) do
    valid_cards = find_must(hand, led, trump_suit, high_trump_value)

    case valid_cards do
      [] -> card in hand
      _ -> card in valid_cards
    end
  end

  @doc """
  Checks if a valid bella play is available.
  We only look at cards remaining here. That the player originally had bella
  must be checked from the runs (when we have the full hand).
  """
  def valid_bella(hand, led, trump_suit, high_trump_value) do
    case has_last_of_bells(hand, trump_suit) do
      {true, card} ->
        case valid_play(card, hand, led, trump_suit, high_trump_value) do
          true -> {true, card}
          false -> false
        end

      false ->
        false
    end
  end

  @doc """
  Checks if the hand contains the last card of a bella pair (King or Queen of trump).
  """
  def has_last_of_bells(hand, trump_suit) do
    has_last_of_bells(hand, trump_suit, nil, 0)
  end

  defp has_last_of_bells([], _suit, bell, 1) do
    {true, bell}
  end

  defp has_last_of_bells([], _suit, _bell, _other) do
    false
  end

  defp has_last_of_bells([%Card{rank: :king, suit: suit} = card | rest], suit, _bell, count) do
    has_last_of_bells(rest, suit, card, count + 1)
  end

  defp has_last_of_bells([%Card{rank: :queen, suit: suit} = card | rest], suit, _bell, count) do
    has_last_of_bells(rest, suit, card, count + 1)
  end

  defp has_last_of_bells([_other | rest], suit, bell, count) do
    has_last_of_bells(rest, suit, bell, count)
  end

  @doc """
  Returns a function that checks if a card is of a given suit.
  """
  def insuit(suit) do
    fn card -> card.suit == suit end
  end

  @doc """
  Find cards that must be played according to the rules.
  Follow suit if you can, otherwise play trump.
  """
  def find_must(hand, led, trump, high_trump_value) do
    cards = best_list(hand, [insuit(led), insuit(trump)])
    find_must_trump(cards, trump, high_trump_value)
  end

  # If our limited cards are trump, filter them to include only those above high_trump_value
  defp find_must_trump([%Card{suit: trump} | _rest] = cards, trump, high_trump_value) do
    high_trump = fn card -> Deck.trump_higher(card.rank, high_trump_value) end
    higher = Enum.filter(cards, high_trump)

    case higher do
      [] -> cards
      _ -> higher
    end
  end

  defp find_must_trump(cards, _trump, _high_trump_value) do
    cards
  end

  @doc """
  Returns the first non-empty result from applying predicates to the hand.
  """
  def best_list(hand, []) do
    hand
  end

  def best_list(hand, [pred | rest]) do
    result = Enum.filter(hand, pred)

    case result do
      [] -> best_list(hand, rest)
      _ -> result
    end
  end
end
