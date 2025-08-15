defmodule Tarabish.ScoringTest do
  use ExUnit.Case, async: true

  alias Tarabish.CardGame

  describe "card scoring" do
    test "trump card values are correct" do
      game_state = create_test_game_state(:hearts)

      # Test trump card values
      jack_hearts = %CardGame.Card{suit: :hearts, rank: :jack}
      nine_hearts = %CardGame.Card{suit: :hearts, rank: 9}
      ace_hearts = %CardGame.Card{suit: :hearts, rank: :ace}
      ten_hearts = %CardGame.Card{suit: :hearts, rank: 10}
      king_hearts = %CardGame.Card{suit: :hearts, rank: :king}
      queen_hearts = %CardGame.Card{suit: :hearts, rank: :queen}
      eight_hearts = %CardGame.Card{suit: :hearts, rank: 8}

      assert CardGame.card_value(game_state, jack_hearts, :hearts) == 20
      assert CardGame.card_value(game_state, nine_hearts, :hearts) == 14
      assert CardGame.card_value(game_state, ace_hearts, :hearts) == 11
      assert CardGame.card_value(game_state, ten_hearts, :hearts) == 10
      assert CardGame.card_value(game_state, king_hearts, :hearts) == 4
      assert CardGame.card_value(game_state, queen_hearts, :hearts) == 3
      assert CardGame.card_value(game_state, eight_hearts, :hearts) == 0
    end

    test "non-trump card values are correct" do
      game_state = create_test_game_state(:spades)

      # Test non-trump card values
      ace_hearts = %CardGame.Card{suit: :hearts, rank: :ace}
      ten_hearts = %CardGame.Card{suit: :hearts, rank: 10}
      king_hearts = %CardGame.Card{suit: :hearts, rank: :king}
      queen_hearts = %CardGame.Card{suit: :hearts, rank: :queen}
      jack_hearts = %CardGame.Card{suit: :hearts, rank: :jack}
      nine_hearts = %CardGame.Card{suit: :hearts, rank: 9}

      assert CardGame.card_value(game_state, ace_hearts, :spades) == 11
      assert CardGame.card_value(game_state, ten_hearts, :spades) == 10
      assert CardGame.card_value(game_state, king_hearts, :spades) == 4
      assert CardGame.card_value(game_state, queen_hearts, :spades) == 3
      assert CardGame.card_value(game_state, jack_hearts, :spades) == 2
      assert CardGame.card_value(game_state, nine_hearts, :spades) == 0
    end
  end

  describe "team scoring" do
    test "calculate_scores computes correct team scores" do
      game_state =
        create_test_game_state(:hearts)
        |> Map.put(:declarer, :north)

      # Create tricks won by each player
      tricks_won = %{
        north: [
          # North won a trick with valuable cards
          [
            # 20 points
            {:north, %CardGame.Card{suit: :hearts, rank: :jack}},
            # 0 points
            {:east, %CardGame.Card{suit: :spades, rank: 8}},
            # 0 points
            {:south, %CardGame.Card{suit: :diamonds, rank: 8}},
            # 0 points
            {:west, %CardGame.Card{suit: :clubs, rank: 8}}
          ]
        ],
        south: [],
        east: [
          # East won a trick with valuable cards
          [
            # 0 points
            {:north, %CardGame.Card{suit: :spades, rank: 8}},
            # 14 points
            {:east, %CardGame.Card{suit: :hearts, rank: 9}},
            # 0 points
            {:south, %CardGame.Card{suit: :diamonds, rank: 8}},
            # 0 points
            {:west, %CardGame.Card{suit: :clubs, rank: 8}}
          ]
        ],
        west: []
      }

      # Calculate scores
      {team1_score, team2_score} = CardGame.calculate_scores(game_state, tricks_won)

      # Team 1 (North + South) should have 20 points + 10 for last trick (declarer's team)
      # Team 2 (East + West) should have 14 points
      # 20 + 10 (last trick)
      assert team1_score == 30
      assert team2_score == 14
    end

    test "bait scoring - declarer team gets less than half" do
      game_state =
        create_test_game_state(:hearts)
        |> Map.put(:declarer, :north)

      # Create tricks where declarer team gets less than half the points
      tricks_won = %{
        north: [
          # North won a trick with low-value cards
          [
            # 0 points (non-trump)
            {:north, %CardGame.Card{suit: :spades, rank: 8}},
            # 0 points (non-trump)
            {:east, %CardGame.Card{suit: :spades, rank: 9}},
            # 0 points (non-trump)
            {:south, %CardGame.Card{suit: :spades, rank: 10}},
            # 2 points (non-trump)
            {:west, %CardGame.Card{suit: :spades, rank: :jack}}
          ]
        ],
        south: [],
        east: [
          # East won a trick with high-value trump cards
          [
            # 20 points (trump)
            {:north, %CardGame.Card{suit: :hearts, rank: :jack}},
            # 14 points (trump)
            {:east, %CardGame.Card{suit: :hearts, rank: 9}},
            # 11 points (trump)
            {:south, %CardGame.Card{suit: :hearts, rank: :ace}},
            # 10 points (trump)
            {:west, %CardGame.Card{suit: :hearts, rank: 10}}
          ]
        ],
        west: []
      }

      # Calculate scores
      {team1_score, _team2_score} = CardGame.calculate_scores(game_state, tricks_won)

      # In bait situation, declarer team gets 0
      # Declarer team (North + South) gets 0 for bait
      assert team1_score == 0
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
      declarer: nil,
      current_player: nil,
      trick: nil,
      tricks_won: %{
        north: [],
        south: [],
        east: [],
        west: []
      },
      team_scores: %{team1: 0, team2: 0},
      winner: nil
    }
  end
end
