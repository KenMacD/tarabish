defmodule Tarabish.CardGame do
  @moduledoc """
  Module to handle the card game logic.
  """

  defstruct [
    :phase,
    :seats,
    :deck,
    :hands,
    :observers,
    :trump_suit,
    :dealer,
    :current_bidder,
    :declarer,
    :current_player,
    :trick,
    :tricks_won,
    :team_scores,
    :winner
  ]

  @type seat :: :north | :south | :east | :west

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

  @type t :: %__MODULE__{
          phase: :waiting | :dealt | :bidding | :dealing_remaining | :playing | :game_over,
          seats: map(),
          deck: list(Card.t()),
          hands: map(),
          observers: map(),
          trump_suit: Card.suit() | nil,
          dealer: seat() | nil,
          current_bidder: seat() | nil,
          declarer: seat() | nil,
          current_player: seat() | nil,
          trick: list({seat(), Card.t()}) | nil,
          tricks_won: map(),
          team_scores: %{team1: integer(), team2: integer()},
          winner: :team1 | :team2 | nil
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
      hands: %{},
      observers: %{},
      trump_suit: nil,
      dealer: nil,
      current_bidder: nil,
      declarer: nil,
      current_player: nil,
      trick: nil,
      tricks_won: %{
        north: [],
        south: [],
        east: [],
        west: []
      },
      team_scores: %{team1: 0, team2: 0},
      winner: nil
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

      # If we're in the bidding or playing phase, reset to waiting
      # because we can't continue with fewer than 4 players
      case game_state.phase do
        :bidding ->
          reset_to_waiting(%{game_state | seats: updated_seats, hands: hands})

        :playing ->
          reset_to_waiting(%{game_state | seats: updated_seats, hands: hands})

        _ ->
          %{game_state | seats: updated_seats, hands: hands}
      end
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

    # Determine the dealer - use existing dealer if set, otherwise randomly select one
    dealer =
      if game_state.dealer do
        game_state.dealer
      else
        case players do
          [] ->
            nil

          player_list ->
            # Randomly select a player from the list
            Enum.random(player_list).seat
        end
      end

    # Determine the first bidder (player to the left of the dealer)
    current_bidder = next_seat(dealer)

    # In Tarabish, the remaining 12 cards are stored as the deck for later dealing
    # Update game state - store the remaining cards in the deck field
    %{
      game_state
      | phase: :bidding,
        hands: hands,
        deck: remaining_deck,
        dealer: dealer,
        current_bidder: current_bidder
    }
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
        deck: create_deck(),
        trump_suit: nil,
        dealer: nil,
        current_bidder: nil,
        declarer: nil,
        current_player: nil,
        trick: nil,
        tricks_won: %{
          north: [],
          south: [],
          east: [],
          west: []
        },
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

  @doc """
  Player makes a bid (chooses a trump suit).
  """
  @spec make_bid(t(), seat(), Card.suit()) :: t()
  def make_bid(game_state, seat, suit) do
    # Verify it's the correct player's turn
    if game_state.current_bidder == seat do
      # Record who made the bid (the declarer)
      # Update the game state with the trump suit and move to dealing phase
      %{
        game_state
        | phase: :dealing_remaining,
          trump_suit: suit,
          declarer: seat,
          current_bidder: nil
      }
    else
      # Not this player's turn, return unchanged
      game_state
    end
  end

  @doc """
  Player passes on bidding.
  """
  @spec pass_bid(t(), seat()) :: t()
  def pass_bid(game_state, seat) do
    # Verify it's the correct player's turn
    if game_state.current_bidder == seat do
      # If the dealer is passing (and they're the current bidder), they're forced to choose
      if game_state.dealer == seat do
        # According to the rules, the dealer is forced to choose a trump suit
        # We'll keep it as the dealer's turn to bid
        game_state
      else
        # Regular player passing
        next_bidder = next_seat(game_state.current_bidder)

        # If we've reached the dealer, they're forced to choose
        if next_bidder == game_state.dealer do
          %{game_state | current_bidder: next_bidder}
        else
          %{game_state | current_bidder: next_bidder}
        end
      end
    else
      # Not this player's turn, return unchanged
      game_state
    end
  end

  @doc """
  Check if it's a player's turn to bid.
  """
  @spec is_players_bid_turn?(t(), seat()) :: boolean()
  def is_players_bid_turn?(game_state, seat) do
    game_state.current_bidder == seat
  end

  @doc """
  Deal the remaining cards to players.
  """
  @spec deal_remaining(t()) :: t()
  def deal_remaining(game_state) do
    # Verify we're in the correct phase
    if game_state.phase == :dealing_remaining do
      # Deal the remaining cards in groups of 3, starting left of the dealer
      remaining_cards = game_state.deck
      players = players_in_order(game_state)

      # Deal 3 cards to each player
      {updated_hands, _remaining_deck} =
        Enum.reduce(players, {game_state.hands, remaining_cards}, fn player, {hands, deck} ->
          if length(deck) >= 3 do
            {cards_for_player, remaining_deck} = Enum.split(deck, 3)
            updated_hand = Map.get(hands, player.id, []) ++ cards_for_player
            {Map.put(hands, player.id, updated_hand), remaining_deck}
          else
            {hands, deck}
          end
        end)

      # Move to playing phase and set the current player to the player left of the dealer
      first_player = next_seat(game_state.dealer)

      %{
        game_state
        | phase: :playing,
          hands: updated_hands,
          deck: [],
          current_player: first_player,
          trick: [],
          tricks_won: %{
            north: [],
            south: [],
            east: [],
            west: []
          }
      }
    else
      # Not in the correct phase, return unchanged
      game_state
    end
  end

  @doc """
  Play a card during the playing phase.
  """
  @spec play_card(t(), seat(), Card.t()) :: t()
  def play_card(game_state, seat, card) do
    # Verify we're in the correct phase
    if game_state.phase == :playing do
      # Verify it's this player's turn
      if game_state.current_player == seat do
        # Get the player's hand
        player_hand = Map.get(game_state.hands, get_player_id(game_state, seat), [])

        # Verify the player has the card
        if card in player_hand do
          # Verify the play is legal (follow suit if possible)
          if is_legal_play?(game_state, seat, card) do
            # Remove the card from the player's hand
            updated_hand = player_hand -- [card]

            updated_hands =
              Map.put(game_state.hands, get_player_id(game_state, seat), updated_hand)

            # Add the card to the current trick
            updated_trick = game_state.trick ++ [{seat, card}]

            # If this is the fourth card in the trick, determine the winner
            if length(updated_trick) == 4 do
              # Determine the winner of the trick
              {winner_seat, _winning_card} = determine_trick_winner(game_state, updated_trick)

              # Add the trick to the winner's tricks
              updated_tricks_won =
                Map.update(game_state.tricks_won, winner_seat, [updated_trick], fn tricks ->
                  [updated_trick | tricks]
                end)

              # Check if this is the last trick (all cards played)
              all_cards_played =
                Enum.all?(updated_hands, fn {_player_id, hand} -> length(hand) == 0 end)

              # If all cards are played, calculate scores and move to next hand
              if all_cards_played do
                # Calculate scores
                {team1_score, team2_score} = calculate_scores(game_state, updated_tricks_won)

                # Update team scores
                updated_team_scores = %{
                  game_state.team_scores
                  | team1: game_state.team_scores.team1 + team1_score,
                    team2: game_state.team_scores.team2 + team2_score
                }

                # Check if a team has won (reached 500 points)
                if updated_team_scores.team1 >= 500 or updated_team_scores.team2 >= 500 do
                  # Game over
                  %{
                    game_state
                    | hands: updated_hands,
                      trick: [],
                      tricks_won: updated_tricks_won,
                      team_scores: updated_team_scores,
                      phase: :game_over,
                      winner: if(updated_team_scores.team1 >= 500, do: :team1, else: :team2)
                  }
                else
                  # Start next hand
                  next_game_state = reset_to_waiting(game_state)

                  %{
                    next_game_state
                    | hands: updated_hands,
                      trick: [],
                      tricks_won: updated_tricks_won,
                      team_scores: updated_team_scores
                  }
                end
              else
                # Continue playing - winner leads the next trick
                %{
                  game_state
                  | hands: updated_hands,
                    trick: [],
                    tricks_won: updated_tricks_won,
                    current_player: winner_seat
                }
              end
            else
              # Move to the next player
              next_player = next_seat(game_state.current_player)

              %{
                game_state
                | hands: updated_hands,
                  trick: updated_trick,
                  current_player: next_player
              }
            end
          else
            # Illegal play, return unchanged
            game_state
          end
        else
          # Player doesn't have the card, return unchanged
          game_state
        end
      else
        # Not this player's turn, return unchanged
        game_state
      end
    else
      # Not in the correct phase, return unchanged
      game_state
    end
  end

  @doc """
  Check if a card play is legal.
  """
  @spec is_legal_play?(t(), seat(), Card.t()) :: boolean()
  def is_legal_play?(game_state, seat, card) do
    # If this is the first card of the trick, any card is legal
    if length(game_state.trick) == 0 do
      true
    else
      # Get the suit of the first card played in the trick (the lead suit)
      {_, lead_card} = hd(game_state.trick)
      lead_suit = lead_card.suit

      # Get the player's hand
      player_hand = Map.get(game_state.hands, get_player_id(game_state, seat), [])

      # Check if the player has cards of the lead suit
      has_lead_suit = Enum.any?(player_hand, fn c -> c.suit == lead_suit end)

      # If the player has cards of the lead suit, they must follow suit
      if has_lead_suit do
        card.suit == lead_suit
      else
        # If the player doesn't have the lead suit, any card is legal
        # In a full implementation, we would also check if they must play a trump
        true
      end
    end
  end

  @doc """
  Get a player's ID from their seat.
  """
  @spec get_player_id(t(), seat()) :: String.t() | nil
  def get_player_id(game_state, seat) do
    player = game_state.seats[seat]
    if player, do: player.id, else: nil
  end

  @doc """
  Get players in seating order, starting left of the dealer.
  """
  @spec players_in_order(t()) :: list(Player.t())
  def players_in_order(game_state) do
    # Get players in clockwise order starting from the seat left of the dealer
    first_seat = next_seat(game_state.dealer)

    # Create the order of seats
    seat_order = [
      first_seat,
      next_seat(first_seat),
      next_seat(next_seat(first_seat)),
      next_seat(next_seat(next_seat(first_seat)))
    ]

    # Get players in that order
    Enum.map(seat_order, fn seat -> game_state.seats[seat] end)
    |> Enum.filter(&(&1 != nil))
  end

  @doc """
  Determine the winner of a trick.
  """
  @spec determine_trick_winner(t(), list({seat(), Card.t()})) :: {seat(), Card.t()}
  def determine_trick_winner(game_state, trick) do
    # The first card determines the lead suit
    {_, lead_card} = hd(trick)
    lead_suit = lead_card.suit

    # Find the winning card
    {winner_seat, winning_card} =
      Enum.reduce(trick, hd(trick), fn {seat, card},
                                       {current_winner_seat, current_winning_card} ->
        if card_beats?(game_state, card, current_winning_card, lead_suit) do
          {seat, card}
        else
          {current_winner_seat, current_winning_card}
        end
      end)

    {winner_seat, winning_card}
  end

  @doc """
  Check if one card beats another in the context of a trick.
  """
  @spec card_beats?(t(), Card.t(), Card.t(), Card.suit()) :: boolean()
  def card_beats?(game_state, card1, card2, lead_suit) do
    trump_suit = game_state.trump_suit

    # If card1 is trump and card2 is not, card1 wins
    if card1.suit == trump_suit and card2.suit != trump_suit do
      true
    else
      # If card2 is trump and card1 is not, card2 wins
      if card2.suit == trump_suit and card1.suit != trump_suit do
        false
      else
        # If both cards are trump, compare their values
        if card1.suit == trump_suit and card2.suit == trump_suit do
          card_value(game_state, card1, trump_suit) > card_value(game_state, card2, trump_suit)
        else
          # If neither card is trump
          # If card1 follows suit and card2 doesn't, card1 wins
          if card1.suit == lead_suit and card2.suit != lead_suit do
            true
          else
            # If card2 follows suit and card1 doesn't, card2 wins
            if card2.suit == lead_suit and card1.suit != lead_suit do
              false
            else
              # If both cards follow suit, compare their values
              if card1.suit == lead_suit and card2.suit == lead_suit do
                card_value(game_state, card1, lead_suit) >
                  card_value(game_state, card2, lead_suit)
              else
                # If neither card follows suit, card1 wins (shouldn't happen in a legal game)
                true
              end
            end
          end
        end
      end
    end
  end

  @doc """
  Get the point value of a card.
  """
  @spec card_value(t(), Card.t(), Card.suit()) :: integer()
  def card_value(_game_state, card, trump_suit) do
    if card.suit == trump_suit do
      # Trump card values
      case card.rank do
        :jack -> 20
        9 -> 14
        :ace -> 11
        10 -> 10
        :king -> 4
        :queen -> 3
        _ -> 0
      end
    else
      # Non-trump card values
      case card.rank do
        :ace -> 11
        10 -> 10
        :king -> 4
        :queen -> 3
        :jack -> 2
        _ -> 0
      end
    end
  end

  @doc """
  Calculate scores for both teams based on tricks won.
  """
  @spec calculate_scores(t(), map()) :: {integer(), integer()}
  def calculate_scores(game_state, tricks_won) do
    # In Tarabish, partners sit opposite each other:
    # Team 1: North and South
    # Team 2: East and West

    # Calculate points for each team
    team1_tricks = tricks_won[:north] ++ tricks_won[:south]
    team2_tricks = tricks_won[:east] ++ tricks_won[:west]

    team1_points =
      Enum.reduce(team1_tricks, 0, fn trick, acc ->
        acc +
          Enum.reduce(trick, 0, fn {_seat, card}, card_acc ->
            card_acc + card_value(game_state, card, game_state.trump_suit)
          end)
      end)

    team2_points =
      Enum.reduce(team2_tricks, 0, fn trick, acc ->
        acc +
          Enum.reduce(trick, 0, fn {_seat, card}, card_acc ->
            card_acc + card_value(game_state, card, game_state.trump_suit)
          end)
      end)

    # Add last trick bonus (10 points to the team that won the last trick)
    # The last trick is the last element in the tricks_won map
    # Simplified approach
    last_trick_winner = game_state.declarer

    # Simplified approach: give last trick bonus to declarer's team
    {team1_final, team2_final} =
      if last_trick_winner in [:north, :south] do
        {team1_points + 10, team2_points}
      else
        {team1_points, team2_points + 10}
      end

    # Check for bait (declarer's team gets less than half the points)
    total_points = team1_final + team2_final

    declarer_team_points =
      if game_state.declarer in [:north, :south] do
        team1_final
      else
        team2_final
      end

    if declarer_team_points < total_points / 2 do
      # Bait - declarer's team gets 0, other team gets all points
      if game_state.declarer in [:north, :south] do
        {0, total_points}
      else
        {total_points, 0}
      end
    else
      if declarer_team_points == total_points / 2 do
        # Half-bait - declarer's team gets 0, other team gets half points
        if game_state.declarer in [:north, :south] do
          {0, div(total_points, 2)}
        else
          {div(total_points, 2), 0}
        end
      else
        # Normal scoring
        {team1_final, team2_final}
      end
    end
  end

  @doc """
  Get the next seat in clockwise order.
  """
  @spec next_seat(seat() | nil) :: seat() | nil
  def next_seat(nil), do: nil
  def next_seat(:north), do: :east
  def next_seat(:east), do: :south
  def next_seat(:south), do: :west
  def next_seat(:west), do: :north

  @doc """
  Get the previous seat in counter-clockwise order.
  """
  @spec previous_seat(seat() | nil) :: seat() | nil
  def previous_seat(nil), do: nil
  def previous_seat(:north), do: :west
  def previous_seat(:west), do: :south
  def previous_seat(:south), do: :east
  def previous_seat(:east), do: :north
end
