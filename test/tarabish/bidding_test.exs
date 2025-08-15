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
      first_bidder = game_state.current_bidder

      # First player makes a bid
      updated_game_state = CardGame.make_bid(game_state, first_bidder, :hearts)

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

      # Deal cards - dealer is randomly selected, first bidder is left of dealer
      game_state = CardGame.deal_cards(game_state)
      first_bidder = game_state.current_bidder
      second_bidder = CardGame.next_seat(first_bidder)

      # First bidder passes
      updated_game_state = CardGame.pass_bid(game_state, first_bidder)
      assert updated_game_state.current_bidder == second_bidder
    end

    test "dealer is forced to choose when bid reaches them" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards - dealer is randomly selected, first bidder is left of dealer
      game_state = CardGame.deal_cards(game_state)
      # Save the dealer and first bidder for later assertions
      dealer = game_state.dealer
      first_bidder = game_state.current_bidder
      expected_second_bidder = CardGame.next_seat(first_bidder)
      expected_third_bidder = CardGame.next_seat(expected_second_bidder)
      _expected_fourth_bidder = CardGame.next_seat(expected_third_bidder)

      # East player passes
      game_state = CardGame.pass_bid(game_state, first_bidder)
      assert game_state.current_bidder == expected_second_bidder

      # South player passes
      game_state = CardGame.pass_bid(game_state, expected_second_bidder)
      assert game_state.current_bidder == expected_third_bidder

      # West player passes - should go to dealer
      updated_game_state = CardGame.pass_bid(game_state, expected_third_bidder)
      assert updated_game_state.current_bidder == dealer
    end

    test "cannot bid out of turn" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards - dealer is randomly selected, first bidder is left of dealer
      game_state = CardGame.deal_cards(game_state)
      _first_bidder_unused = game_state.current_bidder
      assert game_state.current_bidder == CardGame.next_seat(game_state.dealer)

      # Player to the right of the current bidder tries to bid out of turn - should not change state
      other_player = CardGame.next_seat(game_state.current_bidder)
      updated_game_state = CardGame.make_bid(game_state, other_player, :hearts)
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
