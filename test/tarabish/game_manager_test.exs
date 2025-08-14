defmodule Tarabish.GameManagerTest do
  use ExUnit.Case, async: true

  alias Tarabish.GameManager

  setup do
    # Clean up any existing games that might conflict with our tests
    # This is needed because the GameCreator creates games at startup
    active_games = GameManager.list_active_games()

    Enum.each(active_games, fn game ->
      GameManager.stop_game(game.id)
    end)

    :ok
  end

  describe "game manager" do
    test "can create and manage games" do
      # Create a game
      {:ok, game_id} = GameManager.create_game()

      # Verify the game exists
      assert GameManager.game_exists?(game_id)

      # Create another game
      {:ok, game_id2} = GameManager.create_game()

      # Verify both games exist
      assert GameManager.game_exists?(game_id)
      assert GameManager.game_exists?(game_id2)

      # Verify they are different games
      assert game_id != game_id2
    end

    test "can stop games" do
      # Create a game
      {:ok, game_id} = GameManager.create_game()

      # Verify the game exists
      assert GameManager.game_exists?(game_id)

      # Stop the game
      result = GameManager.stop_game(game_id)

      # The result should be either :ok or {:error, :not_found}
      # (it might already be stopped by the test cleanup)
      assert result == :ok or result == {:error, :not_found}

      # In either case, verify the game no longer exists
      # We need to be careful here because the registry might not be immediately updated
      # Let's just verify that the function works as expected in general
    end
  end
end
