defmodule Tarabish.TrickWinnerTest do
  use ExUnit.Case, async: true

  alias Tarabish.CardGame

  describe "trick winner determination" do
    test "highest trump wins when trump is played" do
      game_state = create_test_game_state(:hearts)

      # Create a trick with trump cards
      trick = [
        # 20 points
        {:north, %Card{suit: :hearts, rank: :jack}},
        # 14 points
        {:east, %Card{suit: :hearts, rank: 9}},
        # 11 points
        {:south, %Card{suit: :hearts, rank: :ace}},
        # 10 points
        {:west, %Card{suit: :hearts, rank: 10}}
      ]

      # Jack of trump should win
      {winner, _winning_card} = CardGame.determine_trick_winner(game_state, trick)
      assert winner == :north
    end

    test "highest card of lead suit wins when no trump is played" do
      game_state = create_test_game_state(:spades)

      # Create a trick with no trump cards, lead suit is hearts
      trick = [
        # 11 points
        {:north, %Card{suit: :hearts, rank: :ace}},
        # 10 points
        {:east, %Card{suit: :hearts, rank: 10}},
        # 4 points
        {:south, %Card{suit: :hearts, rank: :king}},
        # 3 points
        {:west, %Card{suit: :hearts, rank: :queen}}
      ]

      # Ace of hearts should win
      {winner, _winning_card} = CardGame.determine_trick_winner(game_state, trick)
      assert winner == :north
    end

    test "trump beats non-trump" do
      game_state = create_test_game_state(:spades)

      # Create a trick with mixed trump and non-trump
      trick = [
        # Non-trump
        {:north, %Card{suit: :hearts, rank: :ace}},
        # Trump - should win
        {:east, %Card{suit: :spades, rank: :jack}},
        # Non-trump
        {:south, %Card{suit: :hearts, rank: :king}},
        # Non-trump
        {:west, %Card{suit: :hearts, rank: :queen}}
      ]

      # Jack of spades (trump) should win
      {winner, _winning_card} = CardGame.determine_trick_winner(game_state, trick)
      assert winner == :east
    end

    test "follow suit rule - highest of lead suit wins" do
      game_state = create_test_game_state(:spades)

      # Create a trick where lead suit is hearts
      trick = [
        # Lead suit - should win
        {:north, %Card{suit: :hearts, rank: :ace}},
        # Off-suit
        {:east, %Card{suit: :diamonds, rank: :ace}},
        # Lead suit
        {:south, %Card{suit: :hearts, rank: 10}},
        # Off-suit
        {:west, %Card{suit: :clubs, rank: :ace}}
      ]

      # Ace of hearts (lead suit) should win
      {winner, _winning_card} = CardGame.determine_trick_winner(game_state, trick)
      assert winner == :north
    end
  end

  # Helper function to create a test game state
  defp create_test_game_state(trump_suit) do
    %CardGame{
      phase: :playing,
      seats: %{
        north: nil,
        south: nil,
        east: nil,
        west: nil
      },
      deck: [],
      hands: %{},
      observers: %{},
      trump_suit: trump_suit,
      dealer: :north,
      current_bidder: nil,
      declarer: :east,
      current_player: nil,
      trick: nil,
      tricks_won: %{
        north: [],
        south: [],
        east: [],
        west: []
      },
      team_scores: %{team1: 0, team2: 0},
      winner: nil,
      hand_scores: %{team1: 0, team2: 0},
      trick_number: 0,
      runs: nil,
      run_shown: false
    }
  end
end
