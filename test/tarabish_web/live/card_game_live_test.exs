defmodule TarabishWeb.CardGameLiveTest do
  use TarabishWeb.ConnCase

  alias TarabishWeb.Components.GameTemplates

  describe "rotate_seats_for_display/2" do
    test "rotates seats correctly for north player" do
      seats = %{
        north: %{name: "North Player"},
        east: %{name: "East Player"},
        south: %{name: "South Player"},
        west: %{name: "West Player"}
      }

      rotated = GameTemplates.rotate_seats_for_display(seats, :north)

      # North player should be at bottom
      # Clockwise arrangement from top should be S-W-N-E
      assert rotated.top.player.name == "South Player"
      assert rotated.right.player.name == "West Player"
      assert rotated.bottom.player.name == "North Player"
      assert rotated.left.player.name == "East Player"
    end

    test "rotates seats correctly for east player" do
      seats = %{
        north: %{name: "North Player"},
        east: %{name: "East Player"},
        south: %{name: "South Player"},
        west: %{name: "West Player"}
      }

      rotated = GameTemplates.rotate_seats_for_display(seats, :east)

      # East player should be at bottom
      # Clockwise arrangement from top should be W-N-E-S
      assert rotated.top.player.name == "West Player"
      assert rotated.right.player.name == "North Player"
      assert rotated.bottom.player.name == "East Player"
      assert rotated.left.player.name == "South Player"
    end

    test "rotates seats correctly for south player" do
      seats = %{
        north: %{name: "North Player"},
        east: %{name: "East Player"},
        south: %{name: "South Player"},
        west: %{name: "West Player"}
      }

      rotated = GameTemplates.rotate_seats_for_display(seats, :south)

      # South player should be at bottom
      # Clockwise arrangement from top should be N-E-S-W
      assert rotated.top.player.name == "North Player"
      assert rotated.right.player.name == "East Player"
      assert rotated.bottom.player.name == "South Player"
      assert rotated.left.player.name == "West Player"
    end

    test "rotates seats correctly for west player" do
      seats = %{
        north: %{name: "North Player"},
        east: %{name: "East Player"},
        south: %{name: "South Player"},
        west: %{name: "West Player"}
      }

      rotated = GameTemplates.rotate_seats_for_display(seats, :west)

      # West player should be at bottom
      # Clockwise arrangement from top should be E-S-W-N
      assert rotated.top.player.name == "East Player"
      assert rotated.right.player.name == "South Player"
      assert rotated.bottom.player.name == "West Player"
      assert rotated.left.player.name == "North Player"
    end
  end
end
