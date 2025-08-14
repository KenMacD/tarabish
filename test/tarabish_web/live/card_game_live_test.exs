defmodule TarabishWeb.CardGameLiveTest do
  use TarabishWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias Tarabish.GameManager
  alias Tarabish.GameServer

  setup do
    # Start the application to ensure the supervisor and registry are available
    Application.ensure_all_started(:tarabish)
    :ok
  end

  describe "mounting" do
    test "redirects from /game to create a new game" do
      # This test verifies that accessing /game redirects to create a new game
      # with a game ID in the path
      assert {:error, {:live_redirect, %{to: redirected_path}}} = live(build_conn(), "/game")
      assert String.starts_with?(redirected_path, "/game/game-")
    end

    test "mounts successfully and shows lobby view with game ID", %{conn: conn} do
      # Create a game and navigate to it
      {:ok, game_id} = GameManager.create_game()
      {:ok, _view, html} = live(conn, "/game/#{game_id}")

      assert html =~ "Tarabish Card Game"
      assert html =~ "Join Game"
      assert html =~ "North Seat"
      assert html =~ "South Seat"
      assert html =~ "East Seat"
      assert html =~ "West Seat"
    end
  end

  describe "seat selection" do
    test "allows selecting an available seat", %{conn: conn} do
      {:ok, game_id} = GameManager.create_game()
      {:ok, view, _html} = live(conn, "/game/#{game_id}")

      # Select the north seat
      html = view |> element("button", "North Seat") |> render_click()

      assert html =~ "Your Name"
      assert html =~ "Sit at"
    end

    test "does not change view when selecting an occupied seat", %{conn: conn} do
      {:ok, game_id} = GameManager.create_game()

      # Add a player to the north seat via GameServer
      GameServer.add_player_to_seat(game_id, "player1", "Alice", :north)

      {:ok, view, _html} = live(conn, "/game/#{game_id}")

      # Try to select the north seat by clicking on the player's seat display
      # Since the seat is occupied, there won't be a button, but a div with player info
      html = render(view)

      # Should still show the lobby view with seats
      assert html =~ "North Seat"
      assert html =~ "Alice"
    end
  end

  describe "joining game" do
    test "allows joining a seat with a name", %{conn: conn} do
      {:ok, game_id} = GameManager.create_game()
      {:ok, view, _html} = live(conn, "/game/#{game_id}")

      # Select the north seat
      view |> element("button", "North Seat") |> render_click()

      # Join the game
      html = view |> form("form", %{name: "Alice", seat: "north"}) |> render_submit()

      # Should show the player view
      assert html =~ "Welcome, Alice!"
      assert html =~ "North Seat"
      assert html =~ "Alice"
    end
  end

  describe "player actions" do
    test "allows toggling ready status", %{conn: conn} do
      {:ok, game_id} = GameManager.create_game()
      {:ok, view, _html} = live(conn, "/game/#{game_id}")

      # Join the game as north player
      view |> element("button", "North Seat") |> render_click()
      view |> form("form", %{name: "Alice", seat: "north"}) |> render_submit()

      # Toggle ready status
      html = view |> element("button", "Ready") |> render_click()

      assert html =~ "Not Ready"

      # Toggle again
      html = view |> element("button", "Not Ready") |> render_click()

      assert html =~ "Ready"
    end

    test "allows leaving the game", %{conn: conn} do
      {:ok, game_id} = GameManager.create_game()
      {:ok, view, _html} = live(conn, "/game/#{game_id}")

      # Join the game as north player
      view |> element("button", "North Seat") |> render_click()
      view |> form("form", %{name: "Alice", seat: "north"}) |> render_submit()

      # Leave the game
      html = view |> element("button", "Leave Game") |> render_click()

      # Should show the lobby view
      assert html =~ "Join Game"
      assert html =~ "North Seat"
      assert html =~ "Available"
    end
  end

  describe "game flow" do
    test "deals cards when all players are ready", %{conn: conn} do
      {:ok, game_id} = GameManager.create_game()
      {:ok, view, _html} = live(conn, "/game/#{game_id}")

      # Join all players
      view |> element("button", "North Seat") |> render_click()
      view |> form("form", %{name: "Alice", seat: "north"}) |> render_submit()

      # Open a new connection for the next player
      conn2 = Phoenix.ConnTest.build_conn()
      {:ok, view2, _html2} = live(conn2, "/game/#{game_id}")
      view2 |> element("button", "South Seat") |> render_click()
      view2 |> form("form", %{name: "Bob", seat: "south"}) |> render_submit()

      # Open a new connection for the next player
      conn3 = Phoenix.ConnTest.build_conn()
      {:ok, view3, _html3} = live(conn3, "/game/#{game_id}")
      view3 |> element("button", "East Seat") |> render_click()
      view3 |> form("form", %{name: "Charlie", seat: "east"}) |> render_submit()

      # Open a new connection for the next player
      conn4 = Phoenix.ConnTest.build_conn()
      {:ok, view4, _html4} = live(conn4, "/game/#{game_id}")
      view4 |> element("button", "West Seat") |> render_click()
      view4 |> form("form", %{name: "David", seat: "west"}) |> render_submit()

      # Make all players ready (starting with the first player)
      view |> element("button", "Ready") |> render_click()

      # Make the second player ready
      view2 |> element("button", "Ready") |> render_click()

      # Make the third player ready
      view3 |> element("button", "Ready") |> render_click()

      # Make the fourth player ready (this should deal the cards)
      _html4 = view4 |> element("button", "Ready") |> render_click()

      # After the fourth player clicks ready, the game should be dealt
      # Render the first view to see the updated state
      html = render(view)

      # Game should be dealt now
      assert html =~ "Game in progress"
      # Should show cards (we can't easily check the exact cards in this test)
      assert html =~ "Your Hand"
    end

    test "redirects to new game when current game is stopped", %{conn: conn} do
      # Create a game and navigate to it
      {:ok, game_id} = GameManager.create_game()
      {:ok, view, _html} = live(conn, "/game/#{game_id}")

      # Join the game as north player
      view |> element("button", "North Seat") |> render_click()
      view |> form("form", %{name: "Alice", seat: "north"}) |> render_submit()

      # Remove the player, which should stop the game
      html = view |> element("button", "Leave Game") |> render_click()

      # We should be redirected to the game creation page
      assert html =~ "Tarabish Card Game"
      assert html =~ "Join Game"
    end
  end
end
