defmodule TarabishWeb.Components.GameTemplatesTest do
  use ExUnit.Case, async: true
  alias TarabishWeb.Components.GameTemplates
  alias Tarabish.Card

  describe "sort_hand/2" do
    test "sorts hand with no trump suit" do
      hand = [
        %Card{suit: :hearts, rank: 7},
        %Card{suit: :spades, rank: :ace},
        %Card{suit: :diamonds, rank: :king},
        %Card{suit: :clubs, rank: 9}
      ]

      sorted = GameTemplates.sort_hand(hand, nil)

      # Should be sorted by suit first, then rank (low to high)
      # Clubs -> Diamonds -> Spades -> Hearts
      # Within each suit, low cards first
      assert [
               %Card{suit: :clubs, rank: 9},
               %Card{suit: :diamonds, rank: :king},
               %Card{suit: :spades, rank: :ace},
               %Card{suit: :hearts, rank: 7}
             ] = sorted
    end

    test "sorts trump suit with Jack and 9 as highest" do
      hand = [
        %Card{suit: :hearts, rank: :jack},
        %Card{suit: :hearts, rank: 9},
        %Card{suit: :hearts, rank: :ace},
        %Card{suit: :hearts, rank: :king}
      ]

      # Hearts is trump
      sorted = GameTemplates.sort_hand(hand, :hearts)

      # For trump suit: low cards first, then king, ace, 9, jack (J and 9 are highest)
      assert [
               %Card{suit: :hearts, rank: :king},
               %Card{suit: :hearts, rank: :ace},
               %Card{suit: :hearts, rank: 9},
               %Card{suit: :hearts, rank: :jack}
             ] = sorted
    end

    test "sorts mixed hand with trump suit" do
      hand = [
        %Card{suit: :hearts, rank: :jack},
        %Card{suit: :clubs, rank: :ace},
        %Card{suit: :hearts, rank: 9},
        %Card{suit: :spades, rank: :ace},
        %Card{suit: :hearts, rank: :king}
      ]

      # Hearts is trump
      sorted = GameTemplates.sort_hand(hand, :hearts)

      # Trump cards should come first (K, 9, J), then non-trump cards (low to high)
      # Non-trump cards: clubs ace, spades ace (sorted by suit)
      assert [
               %Card{suit: :hearts, rank: :king},
               %Card{suit: :hearts, rank: 9},
               %Card{suit: :hearts, rank: :jack},
               %Card{suit: :clubs, rank: :ace},
               %Card{suit: :spades, rank: :ace}
             ] = sorted
    end
  end
end
