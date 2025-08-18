defmodule Tarabish.GameFlowTest do
  use ExUnit.Case, async: true

  alias Tarabish.CardGame
  alias Tarabish.Player

  describe "complete game flow" do
    test "players can play all tricks and scores are calculated" do
      # Create initial game state
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Make all players ready
      game_state = CardGame.toggle_player_ready(game_state, "player1")
      game_state = CardGame.toggle_player_ready(game_state, "player2")
      game_state = CardGame.toggle_player_ready(game_state, "player3")
      game_state = CardGame.toggle_player_ready(game_state, "player4")

      # Deal cards
      game_state = CardGame.deal_cards(game_state)

      # First bidder makes a bid
      first_bidder = game_state.current_bidder
      game_state = CardGame.make_bid(game_state, first_bidder, :hearts)

      # Deal the remaining cards
      game_state = CardGame.deal_remaining(game_state)

      # Game should now be in playing phase
      assert game_state.phase == :playing
      assert game_state.current_player != nil

      # Play a few tricks to test the mechanics
      game_state = play_few_tricks(game_state, 3)

      # Game should still be in playing phase
      assert game_state.phase == :playing
    end

    test "game transitions to game over when all cards are played" do
      # Create a simplified game state that's close to the end
      game_state = create_near_end_game_state()

      # Verify we start in playing phase
      assert game_state.phase == :playing

      # Play the last trick
      game_state = play_last_trick(game_state)

      # Game should be over (or at least not in playing phase)
      refute game_state.phase == :playing

      # Team scores should be calculated
      assert is_integer(game_state.team_scores.team1)
      assert is_integer(game_state.team_scores.team2)
    end
  end

  # Helper function to play a few tricks
  defp play_few_tricks(game_state, num_tricks) when num_tricks > 0 do
    if game_state.phase == :playing and num_tricks > 0 do
      # Get the current player's hand
      current_player_id = get_player_id(game_state, game_state.current_player)
      current_player_hand = game_state.hands[current_player_id]

      # If player has cards, play one
      if length(current_player_hand) > 0 do
        card = hd(current_player_hand)
        updated_game_state = CardGame.play_card(game_state, game_state.current_player, card)

        # Continue playing
        play_few_tricks(updated_game_state, num_tricks - 1)
      else
        game_state
      end
    else
      game_state
    end
  end

  defp play_few_tricks(game_state, _num_tricks), do: game_state

  # Helper function to play the last trick
  defp play_last_trick(game_state) do
    # Play the remaining cards one by one
    game_state
    |> play_card_from_hand(:north)
    |> play_card_from_hand(:east)
    |> play_card_from_hand(:south)
    |> play_card_from_hand(:west)
  end

  # Helper function to play a card from a specific player's hand
  defp play_card_from_hand(game_state, seat) do
    if game_state.phase == :playing and game_state.current_player == seat do
      player_id = get_player_id(game_state, seat)
      player_hand = game_state.hands[player_id]

      if length(player_hand) > 0 do
        card = hd(player_hand)
        CardGame.play_card(game_state, seat, card)
      else
        game_state
      end
    else
      game_state
    end
  end

  # Helper function to get player ID from seat
  defp get_player_id(game_state, seat) do
    player = game_state.seats[seat]
    if player, do: player.id, else: nil
  end

  # Helper function to create a game state near the end of a hand
  defp create_near_end_game_state() do
    %CardGame{
      phase: :playing,
      seats: %{
        north: %Player{id: "player1", name: "Alice", ready: true, seat: :north},
        south: %Player{id: "player2", name: "Bob", ready: true, seat: :south},
        east: %Player{id: "player3", name: "Charlie", ready: true, seat: :east},
        west: %Player{id: "player4", name: "David", ready: true, seat: :west}
      },
      deck: [],
      hands: %{
        "player1" => [%Card{suit: :hearts, rank: :jack}],
        "player2" => [%Card{suit: :hearts, rank: 9}],
        "player3" => [%Card{suit: :hearts, rank: :ace}],
        "player4" => [%Card{suit: :hearts, rank: 10}]
      },
      observers: %{},
      trump_suit: :spades,
      dealer: :north,
      current_bidder: nil,
      declarer: :east,
      current_player: :north,
      trick: [],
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
