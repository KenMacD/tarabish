defmodule TarabishWeb.GameLobbyLiveTest do
  use TarabishWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias Tarabish.GameManager

  setup do
    # Ensure the application is started
    Application.ensure_all_started(:tarabish)
    :ok
  end

  describe "game lobby" do
    test "shows active games and allows creating new ones", %{conn: conn} do
      # Create a game to have something to display
      {:ok, game_id} = GameManager.create_game()

      {:ok, view, html} = live(conn, "/games")

      assert html =~ "Game Lobby"
      assert html =~ game_id
      assert html =~ "Create New Game"

      # Click the create game button
      assert {:error, {:live_redirect, %{to: redirected_path}}} =
               view |> element("button", "Create New Game") |> render_click()

      # Should be redirected to a new game
      assert String.starts_with?(redirected_path, "/game/game-")
    end

    test "redirects from home page to games lobby", %{conn: conn} do
      conn = get(conn, "/")
      assert redirected_to(conn) == "/games"
    end
  end
end
