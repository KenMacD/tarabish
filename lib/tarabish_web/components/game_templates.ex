defmodule TarabishWeb.Components.GameTemplates do
  use Phoenix.Component

  alias TarabishWeb.Components.TablePlayerSeat
  alias TarabishWeb.Components.TrickDisplay
  alias TarabishWeb.Components.LobbyView
  alias TarabishWeb.Components.PlayerView

  # Embed the HEEX templates
  embed_templates "game_templates/heex/*"

  defp get_player_hand(game_state, player_id) do
    Map.get(game_state.hands, player_id, [])
  end

  defp get_player_seat(game_state, player_id) do
    case Enum.find(game_state.seats, fn {_seat, player} ->
           player && player.id == player_id
         end) do
      {seat, _player} -> seat
      nil -> nil
    end
  end

  defp card_display(card) do
    case card.rank do
      :ace -> "A"
      :king -> "K"
      :queen -> "Q"
      :jack -> "J"
      rank when is_integer(rank) -> rank
      _ -> "?"
    end
  end

  defp suit_display(card) do
    case card.suit do
      :hearts -> "♥"
      :diamonds -> "♦"
      :clubs -> "♣"
      :spades -> "♠"
    end
  end

  def rotate_seats_for_display(seats, player_seat) do
    case player_seat do
      :north ->
        # Player at north should be at bottom
        # Display order (clockwise from top): south, west, north, east
        %{
          top: %{seat: :south, player: seats.south},
          right: %{seat: :west, player: seats.west},
          bottom: %{seat: :north, player: seats.north},
          left: %{seat: :east, player: seats.east}
        }

      :east ->
        # Player at east should be at bottom
        # Display order (clockwise from top): west, north, east, south
        %{
          top: %{seat: :west, player: seats.west},
          right: %{seat: :north, player: seats.north},
          bottom: %{seat: :east, player: seats.east},
          left: %{seat: :south, player: seats.south}
        }

      :south ->
        # Player at south should be at bottom
        # Display order (clockwise from top): north, east, south, west
        %{
          top: %{seat: :north, player: seats.north},
          right: %{seat: :east, player: seats.east},
          bottom: %{seat: :south, player: seats.south},
          left: %{seat: :west, player: seats.west}
        }

      :west ->
        # Player at west should be at bottom
        # Display order (clockwise from top): east, north, west, south
        %{
          top: %{seat: :east, player: seats.east},
          right: %{seat: :south, player: seats.south},
          bottom: %{seat: :west, player: seats.west},
          left: %{seat: :north, player: seats.north}
        }

      _ ->
        # Default positioning
        %{
          top: %{seat: :north, player: seats.north},
          right: %{seat: :east, player: seats.east},
          bottom: %{seat: :south, player: seats.south},
          left: %{seat: :west, player: seats.west}
        }
    end
  end
end
