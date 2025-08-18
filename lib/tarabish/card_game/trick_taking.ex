defmodule Tarabish.CardGame.TrickTaking do
  @moduledoc """
  Module to handle trick-taking mechanics in the card game.
  """

  alias Tarabish.Card
  alias Tarabish.CardGame.GameState

  @doc """
  Play a card during the playing phase.
  """
  @spec play_card(GameState.t(), GameState.seat(), Card.t()) :: GameState.t()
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
                {team1_score, team2_score} =
                  Tarabish.CardGame.Scoring.calculate_scores(game_state, updated_tricks_won)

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
                  next_game_state = Tarabish.CardGame.GameFlow.reset_to_waiting(game_state)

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
                    current_player: winner_seat,
                    trick_number: game_state.trick_number + 1
                }
              end
            else
              # Move to the next player
              next_player = Tarabish.CardGame.GameFlow.next_seat(game_state.current_player)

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
  @spec is_legal_play?(GameState.t(), GameState.seat(), Card.t()) :: boolean()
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
  @spec get_player_id(GameState.t(), GameState.seat()) :: String.t() | nil
  def get_player_id(game_state, seat) do
    player = game_state.seats[seat]
    if player, do: player.id, else: nil
  end

  @doc """
  Determine the winner of a trick.
  """
  @spec determine_trick_winner(GameState.t(), list({GameState.seat(), Card.t()})) ::
          {GameState.seat(), Card.t()}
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
  @spec card_beats?(GameState.t(), Card.t(), Card.t(), Card.suit()) :: boolean()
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
          Tarabish.CardGame.Scoring.card_value(game_state, card1, trump_suit) >
            Tarabish.CardGame.Scoring.card_value(game_state, card2, trump_suit)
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
                Tarabish.CardGame.Scoring.card_value(game_state, card1, lead_suit) >
                  Tarabish.CardGame.Scoring.card_value(game_state, card2, lead_suit)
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
end
