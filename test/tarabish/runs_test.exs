defmodule Tarabish.RunsTest do
  use ExUnit.Case, async: true

  alias Tarabish.Runs
  alias Tarabish.Card

  describe "new/2" do
    test "creates run records for each hand" do
      hands = [
        [
          %Card{rank: 10, suit: :spades},
          %Card{rank: 9, suit: :spades},
          %Card{rank: 8, suit: :spades},
          %Card{rank: 7, suit: :spades}
        ]
      ]

      runs = Runs.new(hands, :hearts)
      assert map_size(runs) == 1
      assert %{0 => _record} = runs
    end
  end

  describe "sort_cards_by_value" do
    test "sorts cards by rank value" do
      cards = [
        %Card{rank: 7, suit: :spades},
        %Card{rank: :ace, suit: :spades},
        %Card{rank: :king, suit: :spades}
      ]

      hands = [cards]
      runs = Runs.new(hands, :hearts)
      record = runs[0]

      # The ace should be first (highest value)
      assert [%Card{rank: :ace} | _] = record.to_show
    end
  end

  describe "has_bella/2" do
    test "detects when a player has bella" do
      cards_with_bella = [
        %Card{rank: :king, suit: :hearts},
        %Card{rank: :queen, suit: :hearts},
        %Card{rank: 10, suit: :spades}
      ]

      hands = [cards_with_bella]
      runs = Runs.new(hands, :hearts)

      assert Runs.has_bella(runs, 0) == true
    end

    test "detects when a player doesn't have bella" do
      cards_without_bella = [
        %Card{rank: :king, suit: :hearts},
        %Card{rank: :queen, suit: :spades},
        %Card{rank: 10, suit: :spades}
      ]

      hands = [cards_without_bella]
      runs = Runs.new(hands, :hearts)

      assert Runs.has_bella(runs, 0) == false
    end
  end

  describe "call_run/2" do
    test "returns error when no run exists" do
      cards = [
        %Card{rank: :ace, suit: :spades},
        %Card{rank: :king, suit: :hearts},
        %Card{rank: 10, suit: :clubs}
      ]

      hands = [cards]
      runs = Runs.new(hands, :diamonds)

      assert {{:error, :no_run}, _} = Runs.call_run(runs, 0)
    end

    test "returns run type when run exists" do
      cards = [
        %Card{rank: 10, suit: :spades},
        %Card{rank: 9, suit: :spades},
        %Card{rank: 8, suit: :spades},
        %Card{rank: 7, suit: :spades}
      ]

      hands = [cards]
      runs = Runs.new(hands, :hearts)

      assert {:fifty, _} = Runs.call_run(runs, 0)
    end
  end
end
