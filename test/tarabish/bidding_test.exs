defmodule Tarabish.BiddingTest do
  use ExUnit.Case, async: true

  alias Tarabish.CardGame

  describe "bidding" do
    test "game moves to bidding phase after dealing cards" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards
      updated_game_state = CardGame.deal_cards(game_state)

      assert updated_game_state.phase == :bidding
      assert updated_game_state.dealer != nil
      assert updated_game_state.current_bidder != nil
      # In Tarabish, 12 cards remain in the deck for later dealing
      assert length(updated_game_state.deck) == 12

      for {_player_id, hand} <- updated_game_state.hands do
        # In Tarabish, each player gets 6 cards initially
        assert length(hand) == 6
      end
    end

    test "player can make a bid" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards
      game_state = CardGame.deal_cards(game_state)

      # First player (east) makes a bid
      updated_game_state = CardGame.make_bid(game_state, :east, :hearts)

      assert updated_game_state.phase == :dealing_remaining
      assert updated_game_state.trump_suit == :hearts
      assert updated_game_state.current_bidder == nil
    end

    test "player can pass bid" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards - dealer is north, first bidder is east
      game_state = CardGame.deal_cards(game_state)
      assert game_state.current_bidder == :east

      # East player passes
      updated_game_state = CardGame.pass_bid(game_state, :east)
      assert updated_game_state.current_bidder == :south
    end

    test "dealer is forced to choose when bid reaches them" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards - dealer is north, first bidder is east
      game_state = CardGame.deal_cards(game_state)
      assert game_state.dealer == :north
      assert game_state.current_bidder == :east

      # East player passes
      game_state = CardGame.pass_bid(game_state, :east)
      assert game_state.current_bidder == :south

      # South player passes
      game_state = CardGame.pass_bid(game_state, :south)
      assert game_state.current_bidder == :west

      # West player passes - should go to dealer (north)
      updated_game_state = CardGame.pass_bid(game_state, :west)
      assert updated_game_state.current_bidder == :north
    end

    test "cannot bid out of turn" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards - dealer is north, first bidder is east
      game_state = CardGame.deal_cards(game_state)
      assert game_state.current_bidder == :east

      # South player tries to bid out of turn - should not change state
      updated_game_state = CardGame.make_bid(game_state, :south, :hearts)
      assert updated_game_state == game_state
    end
  end

  describe "seat navigation" do
    test "next_seat returns correct next seat" do
      assert CardGame.next_seat(:north) == :east
      assert CardGame.next_seat(:east) == :south
      assert CardGame.next_seat(:south) == :west
      assert CardGame.next_seat(:west) == :north
      assert CardGame.next_seat(nil) == nil
    end

    test "previous_seat returns correct previous seat" do
      assert CardGame.previous_seat(:north) == :west
      assert CardGame.previous_seat(:west) == :south
      assert CardGame.previous_seat(:south) == :east
      assert CardGame.previous_seat(:east) == :north
      assert CardGame.previous_seat(nil) == nil
    end
  end
end
