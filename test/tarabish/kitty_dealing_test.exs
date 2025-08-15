defmodule Tarabish.RemainingCardsDealingTest do
  use ExUnit.Case, async: true

  alias Tarabish.CardGame

  describe "remaining cards dealing" do
    test "player can make a bid and game moves to dealing_remaining phase" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards
      game_state = CardGame.deal_cards(game_state)
      assert game_state.phase == :bidding
      assert length(game_state.deck) == 12

      # First player (east) makes a bid
      updated_game_state = CardGame.make_bid(game_state, :east, :hearts)

      assert updated_game_state.phase == :dealing_remaining
      assert updated_game_state.trump_suit == :hearts
      assert updated_game_state.declarer == :east
      assert updated_game_state.current_bidder == nil
    end

    test "remaining cards are dealt to players in correct order" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards
      game_state = CardGame.deal_cards(game_state)

      # Make a bid to move to dealing_remaining phase
      game_state = CardGame.make_bid(game_state, game_state.current_bidder, :hearts)
      assert game_state.phase == :dealing_remaining

      # Deal the remaining cards
      updated_game_state = CardGame.deal_remaining(game_state)

      # Game should now be in playing phase
      assert updated_game_state.phase == :playing
      assert length(updated_game_state.deck) == 0

      # Each player should now have 9 cards (6 initial + 3 from remaining)
      for {_player_id, hand} <- updated_game_state.hands do
        assert length(hand) == 9
      end
    end

    test "players are dealt remaining cards in correct order" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards - dealer is north, so first bidder is east
      game_state = CardGame.deal_cards(game_state)

      # Make a bid to move to dealing_remaining phase
      game_state = CardGame.make_bid(game_state, game_state.current_bidder, :hearts)
      assert game_state.phase == :dealing_remaining

      # Check the order of players
      players_in_order = CardGame.players_in_order(game_state)
      player_names_in_order = Enum.map(players_in_order, fn player -> player.name end)
      assert player_names_in_order == ["Charlie", "Bob", "David", "Alice"]
    end
  end
end
