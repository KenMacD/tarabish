defmodule TarabishWeb.Components.GameTemplates do
  use Phoenix.Component

  alias TarabishWeb.Components.TablePlayerSeat
  alias TarabishWeb.Components.TrickDisplay
  alias TarabishWeb.Components.LobbyView
  alias TarabishWeb.Components.PlayerView
  alias TarabishWeb.Components.CardComponent

  # Embed the HEEX templates
  embed_templates "game_templates/heex/*"

  defp get_player_hand(game_state, player_id) do
    hand = Map.get(game_state.hands, player_id, [])
    sort_hand(hand, game_state.trump_suit)
  end

  def sort_hand(hand, nil) do
    # Sort by suit first, then by rank (Ace high)
    # Reverse the order so low cards are on the left
    Enum.sort_by(hand, &{suit_order(&1.suit), rank_value(&1.rank)})
  end

  def sort_hand(hand, trump_suit) do
    # Sort with trump suit priority first, then by suit, then by rank
    # Special case: J and 9 of trump are highest trump cards
    # Reverse the order so low cards are on the left
    Enum.sort_by(hand, fn card ->
      if card.suit == trump_suit do
        # Trump cards come first, with special ordering for J and 9
        case card.rank do
          # Highest trump (but will be reversed)
          :jack -> {0, 100}
          # Second highest trump (but will be reversed)
          9 -> {0, 99}
          # Other trump cards (Ace high, but will be reversed)
          _ -> {0, rank_value(card.rank)}
        end
      else
        # Non-trump cards come after, sorted by suit and rank
        {1, suit_order(card.suit), rank_value(card.rank)}
      end
    end)
  end

  defp rank_value(rank) do
    case rank do
      :ace -> 14
      :king -> 13
      :queen -> 12
      :jack -> 11
      10 -> 10
      9 -> 9
      8 -> 8
      7 -> 7
      6 -> 6
      _ -> 0
    end
  end

  defp suit_order(suit) do
    case suit do
      :clubs -> 1
      :diamonds -> 2
      :spades -> 3
      :hearts -> 4
      _ -> 0
    end
  end

  defp get_player_seat(game_state, player_id) do
    case Enum.find(game_state.seats, fn {_seat, player} ->
           player && player.id == player_id
         end) do
      {seat, _player} -> seat
      nil -> nil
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
