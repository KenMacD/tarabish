defmodule Tarabish.DeckTest do
  use ExUnit.Case
  doctest Tarabish.Deck

  alias Tarabish.Card
  alias Tarabish.Deck

  test "create deck" do
    deck = Deck.new()
    assert length(deck) == 36
    assert List.first(deck) == %Card{rank: 6, suit: :clubs}
    assert List.last(deck) == %Card{rank: :ace, suit: :spades}
  end

  test "high_card" do
    j = %Card{rank: :jack, suit: :clubs}
    n = %Card{rank: 9, suit: :clubs}
    a = %Card{rank: :ace, suit: :clubs}
    t = %Card{rank: 10, suit: :clubs}

    assert Deck.high_card([j, n, a, t]) == [0]
    assert Deck.high_card([j, j, n, a]) == [0, 1]
    assert Deck.high_card([n, j, n, j]) == [1, 3]
  end

  describe "trump_higher" do
    test "jack beats everything" do
      assert Deck.trump_higher(:jack, 8) == true
      assert Deck.trump_higher(9, :jack) == false
      assert Deck.trump_higher(:jack, 9) == true
    end

    test "nine beats ace and ten" do
      assert Deck.trump_higher(9, :ace) == true
      assert Deck.trump_higher(:ace, 10) == true
      assert Deck.trump_higher(10, :king) == true
      assert Deck.trump_higher(8, 7) == true
    end
  end

  describe "nontrump_higher" do
    test "ace and ten special ordering" do
      assert Deck.nontrump_higher(:ace, 10) == true
      assert Deck.nontrump_higher(10, :king) == true
      assert Deck.nontrump_higher(:king, :jack) == true
      assert Deck.nontrump_higher(9, 8) == true
    end
  end

  describe "scorer" do
    test "scores cards correctly" do
      s = Deck.scorer(:clubs)

      assert s.(%Card{rank: :jack, suit: :clubs}) == 20
      assert s.(%Card{rank: :jack, suit: :spades}) == 2
      assert s.(%Card{rank: 9, suit: :clubs}) == 14
      assert s.(%Card{rank: 9, suit: :diamonds}) == 0
      assert s.(%Card{rank: :ace, suit: :clubs}) == 11
      assert s.(%Card{rank: :ace, suit: :hearts}) == 11
      assert s.(%Card{rank: 10, suit: :clubs}) == 10
      assert s.(%Card{rank: 10, suit: :diamonds}) == 10
      assert s.(%Card{rank: :king, suit: :clubs}) == 4
      assert s.(%Card{rank: :queen, suit: :clubs}) == 3
      assert s.(%Card{rank: 8, suit: :clubs}) == 0
      assert s.(%Card{rank: 7, suit: :hearts}) == 0
      assert s.(%Card{rank: 6, suit: :diamonds}) == 0
    end
  end

  describe "score_cards" do
    test "scores hands correctly with different trump suits" do
      hand = [
        %Card{rank: :jack, suit: :clubs},
        %Card{rank: 9, suit: :clubs},
        %Card{rank: :jack, suit: :spades},
        %Card{rank: 9, suit: :hearts}
      ]

      assert Deck.score_cards(hand, :clubs) == 20 + 14 + 2
      assert Deck.score_cards(hand, :hearts) == 14 + 2 + 2
      assert Deck.score_cards(hand, :spades) == 20 + 2
      assert Deck.score_cards(hand, :diamonds) == 2 + 2
    end
  end
end
