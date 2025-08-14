defmodule Tarabish.CardGameTest do
  use ExUnit.Case, async: true

  alias Tarabish.CardGame

  describe "init_game/0" do
    test "creates a new game with initial state" do
      game_state = CardGame.init_game()

      assert game_state.phase == :waiting
      assert game_state.seats.north == nil
      assert game_state.seats.south == nil
      assert game_state.seats.east == nil
      assert game_state.seats.west == nil
      assert game_state.hands == %{}
      # Tarabish uses a 36-card deck (6 through Ace of each suit)
      assert length(game_state.deck) == 36
    end
  end

  describe "available_seats/1" do
    test "returns all seats when game is empty" do
      game_state = CardGame.init_game()
      seats = CardGame.available_seats(game_state)

      assert length(seats) == 4
      assert Enum.member?(seats, :north)
      assert Enum.member?(seats, :south)
      assert Enum.member?(seats, :east)
      assert Enum.member?(seats, :west)
    end

    test "returns only available seats when some are occupied" do
      game_state = CardGame.init_game()
      player_id = "player1"
      player_name = "Alice"

      game_state = CardGame.add_player_to_seat(game_state, player_id, player_name, :north)
      seats = CardGame.available_seats(game_state)

      assert length(seats) == 3
      refute Enum.member?(seats, :north)
      assert Enum.member?(seats, :south)
      assert Enum.member?(seats, :east)
      assert Enum.member?(seats, :west)
    end
  end

  describe "add_player_to_seat/4" do
    test "adds a player to an available seat" do
      game_state = CardGame.init_game()
      player_id = "player1"
      player_name = "Alice"

      updated_game_state = CardGame.add_player_to_seat(game_state, player_id, player_name, :north)
      north_player = updated_game_state.seats.north

      assert north_player != nil
      assert north_player.id == player_id
      assert north_player.name == player_name
      assert north_player.seat == :north
      assert north_player.ready == false
    end

    test "does not add a player to an occupied seat" do
      game_state = CardGame.init_game()
      player1_id = "player1"
      player1_name = "Alice"

      # Add first player
      game_state = CardGame.add_player_to_seat(game_state, player1_id, player1_name, :north)

      # Try to add second player to the same seat
      player2_id = "player2"
      player2_name = "Bob"

      updated_game_state =
        CardGame.add_player_to_seat(game_state, player2_id, player2_name, :north)

      # Should still be the first player
      north_player = updated_game_state.seats.north
      assert north_player.id == player1_id
      assert north_player.name == player1_name
    end
  end

  describe "remove_player/2" do
    test "removes a player from their seat" do
      game_state = CardGame.init_game()
      player_id = "player1"
      player_name = "Alice"

      # Add player
      game_state = CardGame.add_player_to_seat(game_state, player_id, player_name, :north)
      assert game_state.seats.north != nil

      # Remove player
      updated_game_state = CardGame.remove_player(game_state, player_id)
      assert updated_game_state.seats.north == nil
    end
  end

  describe "toggle_player_ready/2" do
    test "toggles a player's ready status" do
      game_state = CardGame.init_game()
      player_id = "player1"
      player_name = "Alice"

      # Add player
      game_state = CardGame.add_player_to_seat(game_state, player_id, player_name, :north)
      assert game_state.seats.north.ready == false

      # Toggle ready status
      updated_game_state = CardGame.toggle_player_ready(game_state, player_id)
      assert updated_game_state.seats.north.ready == true

      # Toggle again
      updated_game_state = CardGame.toggle_player_ready(updated_game_state, player_id)
      assert updated_game_state.seats.north.ready == false
    end
  end

  describe "all_players_ready?/1" do
    test "returns false when not all seats are occupied" do
      game_state = CardGame.init_game()
      player_id = "player1"
      player_name = "Alice"

      game_state = CardGame.add_player_to_seat(game_state, player_id, player_name, :north)
      assert CardGame.all_players_ready?(game_state) == false
    end

    test "returns false when all seats are occupied but not all ready" do
      game_state = CardGame.init_game()

      # Add all players but don't make them ready
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      assert CardGame.all_players_ready?(game_state) == false
    end

    test "returns true when all seats are occupied and all players are ready" do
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

      assert CardGame.all_players_ready?(game_state) == true
    end
  end

  describe "deal_cards/1" do
    test "deals 6 cards to each player when all seats are occupied" do
      game_state = CardGame.init_game()

      # Add all players
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      # Deal cards
      updated_game_state = CardGame.deal_cards(game_state)

      assert updated_game_state.phase == :dealt
      assert map_size(updated_game_state.hands) == 4
      # In Tarabish, 12 cards remain as the kitty
      assert length(updated_game_state.kitty) == 12
      # The deck should be empty after dealing
      assert length(updated_game_state.deck) == 0

      for {_player_id, hand} <- updated_game_state.hands do
        # In Tarabish, each player gets 6 cards initially
        assert length(hand) == 6
      end
    end
  end

  describe "reset_to_waiting/1" do
    test "resets game to waiting phase while keeping players" do
      game_state = CardGame.init_game()

      # Add all players and make them ready
      game_state = CardGame.add_player_to_seat(game_state, "player1", "Alice", :north)
      game_state = CardGame.add_player_to_seat(game_state, "player2", "Bob", :south)
      game_state = CardGame.add_player_to_seat(game_state, "player3", "Charlie", :east)
      game_state = CardGame.add_player_to_seat(game_state, "player4", "David", :west)

      game_state = CardGame.toggle_player_ready(game_state, "player1")
      game_state = CardGame.toggle_player_ready(game_state, "player2")
      game_state = CardGame.toggle_player_ready(game_state, "player3")
      game_state = CardGame.toggle_player_ready(game_state, "player4")

      # Deal cards
      game_state = CardGame.deal_cards(game_state)
      assert game_state.phase == :dealt
      assert map_size(game_state.hands) == 4
      assert game_state.kitty != nil

      # Reset to waiting
      updated_game_state = CardGame.reset_to_waiting(game_state)

      assert updated_game_state.phase == :waiting
      assert updated_game_state.hands == %{}
      assert updated_game_state.kitty == nil

      # Players should still be in their seats
      assert updated_game_state.seats.north != nil
      assert updated_game_state.seats.south != nil
      assert updated_game_state.seats.east != nil
      assert updated_game_state.seats.west != nil

      # Players should not be ready
      assert updated_game_state.seats.north.ready == false
      assert updated_game_state.seats.south.ready == false
      assert updated_game_state.seats.east.ready == false
      assert updated_game_state.seats.west.ready == false
    end
  end
end
