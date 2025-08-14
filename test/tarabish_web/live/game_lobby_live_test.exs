defmodule TarabishWeb.GameLobbyLiveTest do
  use TarabishWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias Tarabish.GameManager

  setup do
    # Ensure the application is started
    Application.ensure_all_started(:tarabish)

    # Clean up any existing games that might conflict with our tests
    # This is needed because the GameCreator creates games at startup
    active_games = GameManager.list_active_games()

    Enum.each(active_games, fn game ->
      GameManager.stop_game(game.id)
    end)

    :ok
  end

  describe "game lobby" do
    test "shows active games", %{conn: conn} do
      # Create a game to have something to display
      {:ok, game_id} = GameManager.create_game()

      {:ok, _view, html} = live(conn, "/games")

      assert html =~ "Game Lobby"
      assert html =~ game_id
    end

    test "redirects from home page to games lobby", %{conn: conn} do
      conn = get(conn, "/")
      assert redirected_to(conn) == "/games"
    end
  end
end
