defmodule Tarabish.GameServerTest do
  use ExUnit.Case, async: true

  alias Tarabish.GameManager
  alias Tarabish.GameServer

  setup do
    # Create a new game for each test
    {:ok, game_id} = GameManager.create_game()
    {:ok, game_id: game_id}
  end

  describe "game server" do
    test "starts with initial game state", %{game_id: game_id} do
      game_state = GameServer.get_game_state(game_id)

      assert game_state.phase == :waiting
      assert game_state.seats.north == nil
      assert game_state.seats.south == nil
      assert game_state.seats.east == nil
      assert game_state.seats.west == nil
    end

    test "can add a player to a seat", %{game_id: game_id} do
      player_id = "player1"
      player_name = "Alice"

      game_state = GameServer.add_player_to_seat(game_id, player_id, player_name, :north)
      north_player = game_state.seats.north

      assert north_player != nil
      assert north_player.id == player_id
      assert north_player.name == player_name
      assert north_player.seat == :north
    end

    test "can remove a player", %{game_id: game_id} do
      player_id = "player1"
      player_name = "Alice"

      # Add player
      GameServer.add_player_to_seat(game_id, player_id, player_name, :north)
      game_state = GameServer.get_game_state(game_id)
      assert game_state.seats.north != nil

      # Remove player
      updated_game_state = GameServer.remove_player(game_id, player_id)
      assert updated_game_state.seats.north == nil
    end

    test "can toggle player ready status", %{game_id: game_id} do
      player_id = "player1"
      player_name = "Alice"

      # Add player
      GameServer.add_player_to_seat(game_id, player_id, player_name, :north)

      # Toggle ready status
      game_state = GameServer.toggle_player_ready(game_id, player_id)
      assert game_state.seats.north.ready == true

      # Toggle again
      game_state = GameServer.toggle_player_ready(game_id, player_id)
      assert game_state.seats.north.ready == false
    end

    test "deals cards when all players are ready", %{game_id: game_id} do
      # Add all players
      GameServer.add_player_to_seat(game_id, "player1", "Alice", :north)
      GameServer.add_player_to_seat(game_id, "player2", "Bob", :south)
      GameServer.add_player_to_seat(game_id, "player3", "Charlie", :east)
      GameServer.add_player_to_seat(game_id, "player4", "David", :west)

      # Make all players ready
      GameServer.toggle_player_ready(game_id, "player1")
      GameServer.toggle_player_ready(game_id, "player2")
      GameServer.toggle_player_ready(game_id, "player3")
      game_state = GameServer.toggle_player_ready(game_id, "player4")

      # Game should be dealt now
      assert game_state.phase == :dealt
      assert map_size(game_state.hands) == 4
      # In Tarabish, 12 cards remain as the kitty
      assert length(game_state.kitty) == 12
      # The deck should be empty after dealing
      assert length(game_state.deck) == 0

      for {_player_id, hand} <- game_state.hands do
        # In Tarabish, each player gets 6 cards initially
        assert length(hand) == 6
      end
    end

    test "resets to waiting phase when a player leaves after cards are dealt", %{game_id: game_id} do
      # Add all players
      GameServer.add_player_to_seat(game_id, "player1", "Alice", :north)
      GameServer.add_player_to_seat(game_id, "player2", "Bob", :south)
      GameServer.add_player_to_seat(game_id, "player3", "Charlie", :east)
      GameServer.add_player_to_seat(game_id, "player4", "David", :west)

      # Make all players ready
      GameServer.toggle_player_ready(game_id, "player1")
      GameServer.toggle_player_ready(game_id, "player2")
      GameServer.toggle_player_ready(game_id, "player3")
      game_state = GameServer.toggle_player_ready(game_id, "player4")

      # Game should be dealt now
      assert game_state.phase == :dealt

      # Remove a player
      updated_game_state = GameServer.remove_player(game_id, "player1")

      # Game should be reset to waiting
      assert updated_game_state.phase == :waiting
      assert updated_game_state.hands == %{}
      assert updated_game_state.kitty == nil

      # Players should still be in their seats (except the one who left)
      assert updated_game_state.seats.north == nil
      assert updated_game_state.seats.south != nil
      assert updated_game_state.seats.east != nil
      assert updated_game_state.seats.west != nil

      # Players should not be ready
      assert updated_game_state.seats.south.ready == false
      assert updated_game_state.seats.east.ready == false
      assert updated_game_state.seats.west.ready == false
    end
  end
end
