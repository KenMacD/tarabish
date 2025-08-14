defmodule Tarabish.CardGame do
  @moduledoc """
  Module to handle the card game logic.
  """

  defstruct [
    :phase,
    :seats,
    :deck,
    :kitty,
    :hands,
    :observers
  ]

  defmodule Player do
    @moduledoc """
    Represents a player in the card game.
    """
    defstruct [:id, :name, :ready, :seat]

    @type t :: %__MODULE__{
            id: String.t(),
            name: String.t(),
            ready: boolean(),
            seat: Tarabish.CardGame.seat()
          }
  end

  defmodule Card do
    @moduledoc """
    Represents a playing card.
    """
    defstruct [:suit, :rank]

    @type suit :: :hearts | :diamonds | :clubs | :spades
    @type rank :: :ace | 2..10 | :jack | :queen | :king
    @type t :: %__MODULE__{suit: suit(), rank: rank()}
  end

  @type seat :: :north | :south | :east | :west
  @type t :: %__MODULE__{
          phase: :waiting | :dealt,
          seats: map(),
          deck: list(Card.t()),
          kitty: list(Card.t()) | nil,
          hands: map(),
          observers: map()
        }

  @doc """
  Initialize a new game state.
  """
  @spec init_game() :: t()
  def init_game() do
    %__MODULE__{
      phase: :waiting,
      seats: %{
        north: nil,
        south: nil,
        east: nil,
        west: nil
      },
      deck: create_deck(),
      kitty: nil,
      hands: %{},
      observers: %{}
    }
  end

  @doc """
  Create a Tarabish deck (36 cards with 6 through Ace of each suit).
  """
  @spec create_deck() :: list(Card.t())
  def create_deck() do
    suits = [:hearts, :diamonds, :clubs, :spades]
    # Tarabish uses cards 6 through Ace only
    ranks = [6, 7, 8, 9, 10, :jack, :queen, :king, :ace]

    for suit <- suits, rank <- ranks do
      %Card{suit: suit, rank: rank}
    end
  end

  @doc """
  Get list of available seats.
  """
  @spec available_seats(t()) :: list(seat())
  def available_seats(game_state) do
    game_state.seats
    |> Enum.filter(fn {_seat, player} -> is_nil(player) end)
    |> Enum.map(fn {seat, _player} -> seat end)
  end

  @doc """
  Check if a seat is available.
  """
  @spec seat_available?(t(), seat()) :: boolean()
  def seat_available?(game_state, seat) do
    is_nil(game_state.seats[seat])
  end

  @doc """
  Add a player to a specific seat.
  """
  @spec add_player_to_seat(t(), String.t(), String.t(), seat()) :: t()
  def add_player_to_seat(game_state, player_id, player_name, seat) do
    if seat_available?(game_state, seat) and Enum.count(players(game_state)) < 4 do
      player = %Player{id: player_id, name: player_name, ready: false, seat: seat}
      updated_seats = Map.put(game_state.seats, seat, player)
      %{game_state | seats: updated_seats}
    else
      game_state
    end
  end

  @doc """
  Remove a player from the game.
  """
  @spec remove_player(t(), String.t()) :: t()
  def remove_player(game_state, player_id) do
    # Find the player's seat
    {seat, _player} =
      Enum.find(game_state.seats, fn {_seat, player} ->
        player && player.id == player_id
      end) || {nil, nil}

    if seat do
      # Remove player from their seat
      updated_seats = Map.put(game_state.seats, seat, nil)
      hands = Map.delete(game_state.hands, player_id)
      %{game_state | seats: updated_seats, hands: hands}
    else
      game_state
    end
  end

  @doc """
  Toggle a player's ready status.
  """
  @spec toggle_player_ready(t(), String.t()) :: t()
  def toggle_player_ready(game_state, player_id) do
    updated_seats =
      Enum.into(game_state.seats, %{}, fn {seat, player} ->
        if player && player.id == player_id do
          {seat, %{player | ready: !player.ready}}
        else
          {seat, player}
        end
      end)

    %{game_state | seats: updated_seats}
  end

  @doc """
  Get all players in the game.
  """
  @spec players(t()) :: list(Player.t())
  def players(game_state) do
    game_state.seats
    |> Map.values()
    |> Enum.filter(&(&1 != nil))
  end

  @doc """
  Check if all players are ready.
  """
  @spec all_players_ready?(t()) :: boolean()
  def all_players_ready?(game_state) do
    players = players(game_state)
    length(players) == 4 and Enum.all?(players, & &1.ready)
  end

  @doc """
  Add an observer to the game.
  """
  @spec add_observer(t(), String.t(), String.t()) :: t()
  def add_observer(game_state, observer_id, observer_name) do
    %{
      game_state
      | observers: Map.put(game_state.observers, observer_id, observer_name)
    }
  end

  @doc """
  Remove an observer from the game.
  """
  @spec remove_observer(t(), String.t()) :: t()
  def remove_observer(game_state, observer_id) do
    %{
      game_state
      | observers: Map.delete(game_state.observers, observer_id)
    }
  end

  @doc """
  Get all observers in the game.
  """
  @spec observers(t()) :: map()
  def observers(game_state) do
    game_state.observers
  end

  @doc """
  Get total number of people (players + observers) in the game.
  """
  @spec total_people(t()) :: non_neg_integer()
  def total_people(game_state) do
    player_count = length(players(game_state))
    observer_count = map_size(game_state.observers)
    player_count + observer_count
  end

  @doc """
  Deal cards to all players.
  """
  @spec deal_cards(t()) :: t()
  def deal_cards(game_state) do
    # Get all players
    players = players(game_state)

    # Shuffle the deck
    shuffled_deck = Enum.shuffle(game_state.deck)

    # Deal 6 cards to each player
    {hands, remaining_deck} =
      Enum.reduce(players, {%{}, shuffled_deck}, fn player, {acc_hands, deck} ->
        {player_cards, remaining_deck} = Enum.split(deck, 6)
        {Map.put(acc_hands, player.id, player_cards), remaining_deck}
      end)

    # In Tarabish, the remaining 12 cards form the "kitty"
    # Store the kitty in the game state for later use
    # Update game state - clear the deck and store the kitty
    %{game_state | phase: :dealt, hands: hands, deck: [], kitty: remaining_deck}
  end

  @doc """
  Reset game to waiting phase, keeping players but clearing hands and ready status.
  """
  @spec reset_to_waiting(t()) :: t()
  def reset_to_waiting(game_state) do
    # Reset to waiting phase, keep players but clear hands and ready status
    %{
      game_state
      | phase: :waiting,
        hands: %{},
        kitty: nil,
        seats:
          Enum.into(game_state.seats, %{}, fn {seat, player} ->
            if player do
              {seat, %{player | ready: false}}
            else
              {seat, player}
            end
          end)
    }
  end

  @doc """
  Get the kitty (12 hidden cards) from the game state.
  """
  @spec get_kitty(t()) :: list(Card.t()) | nil
  def get_kitty(game_state) do
    game_state.kitty
  end
end
