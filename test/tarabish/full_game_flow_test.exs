defmodule Tarabish.FullGameFlowTest do
  use ExUnit.Case, async: true

  alias Tarabish.CardGame

  describe "full game flow" do
    test "players receive 9 cards after trump is chosen" do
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

      # At this point, cards should be dealt and game should be in bidding phase
      assert game_state.phase == :bidding
      assert map_size(game_state.hands) == 4

      # Each player should have 6 cards
      for {_player_id, hand} <- game_state.hands do
        assert length(hand) == 6
      end

      # The first bidder should be left of the dealer
      expected_first_bidder = CardGame.next_seat(game_state.dealer)
      assert game_state.current_bidder == expected_first_bidder

      # First bidder makes a bid
      game_state = CardGame.make_bid(game_state, expected_first_bidder, :hearts)

      # Game should now be in dealing_remaining phase
      assert game_state.phase == :dealing_remaining

      # Deal the remaining cards
      final_game_state = CardGame.deal_remaining(game_state)

      # Game should now be in playing phase
      assert final_game_state.phase == :playing

      # Each player should now have 9 cards (6 initial + 3 from remaining)
      for {_player_id, hand} <- final_game_state.hands do
        assert length(hand) == 9
      end

      # The deck should be empty
      assert length(final_game_state.deck) == 0
    end

    test "players can play cards during playing phase" do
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

      # Get the current player's ID
      current_player_id =
        case game_state.current_player do
          :north -> "player1"
          :south -> "player2"
          :east -> "player3"
          :west -> "player4"
        end

      # Get the current player's hand
      current_player_hand = game_state.hands[current_player_id]

      # Player should have 9 cards
      assert length(current_player_hand) == 9

      # Play the first card
      first_card = hd(current_player_hand)
      game_state = CardGame.play_card(game_state, game_state.current_player, first_card)

      # Trick should now have one card
      assert length(game_state.trick) == 1

      # Current player should have moved to the next player
      expected_next_player = CardGame.next_seat(game_state.dealer)
      assert game_state.current_player != expected_next_player
    end
  end
end
