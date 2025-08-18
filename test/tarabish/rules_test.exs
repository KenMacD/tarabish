defmodule Tarabish.RulesTest do
  use ExUnit.Case
  doctest Tarabish.Rules

  alias Tarabish.Rules
  alias Tarabish.Card

  # Helper function to create cards
  defp card(rank, suit) do
    %Card{rank: rank, suit: suit}
  end

  describe "valid_play in suit" do
    setup do
      hand = [
        card(6, :spades),
        card(7, :spades),
        card(8, :spades),
        card(9, :spades),
        card(6, :clubs),
        card(7, :clubs),
        card(8, :clubs),
        card(9, :clubs),
        card(6, :diamonds)
      ]

      %{hand: hand}
    end

    test "follow suit", %{hand: hand} do
      # Must follow suit
      assert Rules.valid_play(card(6, :spades), hand, :spades, :diamonds, 0) == true
      assert Rules.valid_play(card(6, :clubs), hand, :spades, :diamonds, 0) == false
    end

    test "play trump when can't follow suit", %{hand: hand} do
      # Must play trump when can't follow suit
      assert Rules.valid_play(card(6, :diamonds), hand, :hearts, :diamonds, 0) == true
      assert Rules.valid_play(card(6, :spades), hand, :hearts, :diamonds, 0) == false
    end

    test "play high trump when trumping", %{hand: hand} do
      # Must play high trump
      assert Rules.valid_play(card(6, :spades), hand, :spades, :spades, 10) == false
      assert Rules.valid_play(card(9, :spades), hand, :spades, :spades, 0) == true
    end

    test "play anything when no constraints", %{hand: hand} do
      # No good cards, play anything (that you have)
      assert Rules.valid_play(card(6, :spades), hand, :hearts, :hearts, 0) == true
      assert Rules.valid_play(card(9, :spades), hand, :hearts, :hearts, 0) == true
      assert Rules.valid_play(card(9, :clubs), hand, :hearts, :hearts, 0) == true
      assert Rules.valid_play(card(6, :diamonds), hand, :hearts, :hearts, 0) == true

      # But must have the card
      assert Rules.valid_play(card(6, :hearts), hand, :hearts, :hearts, 0) == false
      assert Rules.valid_play(card(:jack, :hearts), hand, :hearts, :hearts, 0) == false
    end
  end

  describe "has_last_of_bells" do
    setup do
      king = card(:king, :clubs)
      queen = card(:queen, :clubs)

      hand = [
        card(6, :spades),
        card(7, :spades),
        card(8, :spades),
        card(9, :spades),
        card(6, :clubs),
        card(7, :clubs),
        card(8, :clubs),
        card(9, :clubs),
        card(6, :diamonds)
      ]

      %{king: king, queen: queen, hand: hand}
    end

    test "has king only", %{king: king, hand: hand} do
      assert Rules.has_last_of_bells([king | hand], :clubs) == {true, king}
    end

    test "has both king and queen", %{king: king, queen: queen, hand: hand} do
      assert Rules.has_last_of_bells([king, queen | hand], :clubs) == false
      assert Rules.has_last_of_bells(hand ++ [king, queen], :clubs) == false
    end

    test "has queen only", %{queen: queen, hand: hand} do
      assert Rules.has_last_of_bells([queen | hand], :clubs) == {true, queen}
    end
  end
end
