defmodule Tarabish.GameManager do
  @moduledoc """
  Manages multiple game sessions, handles game creation, and lookup.
  """

  alias Tarabish.GameServer
  alias Tarabish.CardGame

  @type game_id :: String.t()

  @doc """
  Creates a new game session with a specific game ID.
  Returns the game ID for players to join.
  """
  @spec create_game_with_id(game_id()) :: {:ok, game_id()} | {:error, any()}
  def create_game_with_id(game_id) do
    case DynamicSupervisor.start_child(Tarabish.GameSupervisor, {GameServer, game_id: game_id}) do
      {:ok, _pid} ->
        {:ok, game_id}

      {:error, reason} ->
        {:error, reason}
    end
  end

  @doc """
  Creates a new game session with a unique game ID.
  Returns the game ID for players to join.
  """
  @spec create_game() :: {:ok, game_id()} | {:error, any()}
  def create_game() do
    game_id = generate_game_id()

    case DynamicSupervisor.start_child(Tarabish.GameSupervisor, {GameServer, game_id: game_id}) do
      {:ok, _pid} ->
        {:ok, game_id}

      {:error, reason} ->
        {:error, reason}
    end
  end

  @doc """
  Checks if a game exists and is running.
  """
  @spec game_exists?(game_id()) :: boolean()
  def game_exists?(game_id) do
    case Registry.lookup(Tarabish.GameRegistry, game_id) do
      [{_pid, _}] -> true
      [] -> false
    end
  end

  @doc """
  Gets the game server PID for a specific game ID.
  """
  @spec get_game_pid(game_id()) :: {:ok, pid()} | {:error, :not_found}
  def get_game_pid(game_id) do
    case Registry.lookup(Tarabish.GameRegistry, game_id) do
      [{pid, _}] -> {:ok, pid}
      [] -> {:error, :not_found}
    end
  end

  @doc """
  Lists all active games with their basic information.
  """
  @spec list_active_games() :: [%{id: game_id(), player_count: non_neg_integer(), status: atom()}]
  def list_active_games() do
    case Registry.select(Tarabish.GameRegistry, [{{:"$1", :_, :_}, [], [:"$1"]}]) do
      [] ->
        []

      game_ids ->
        Enum.map(game_ids, fn game_id ->
          try do
            case GameServer.get_game_state(game_id) do
              nil ->
                nil

              game_state ->
                players = CardGame.players(game_state)

                %{
                  id: game_id,
                  player_count: length(players),
                  total_people: CardGame.total_people(game_state),
                  status: game_state.phase
                }
            end
          rescue
            # Handle the case where the process is not alive
            _ -> nil
          end
        end)
        |> Enum.reject(&is_nil/1)
    end
  end

  @doc """
  Stops a game session.
  """
  @spec stop_game(game_id()) :: :ok | {:error, :not_found}
  def stop_game(game_id) do
    case Registry.lookup(Tarabish.GameRegistry, game_id) do
      [{pid, _}] ->
        case DynamicSupervisor.terminate_child(Tarabish.GameSupervisor, pid) do
          :ok -> :ok
          {:error, :not_found} -> {:error, :not_found}
        end

      [] ->
        {:error, :not_found}
    end
  end

  # Private helper functions

  defp generate_game_id do
    "game-#{System.unique_integer([:positive])}"
  end
end
