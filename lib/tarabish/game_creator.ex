defmodule Tarabish.GameCreator do
  @moduledoc """
  A GenServer that creates initial games when the application starts.
  """

  use GenServer
  alias Tarabish.GameManager

  def start_link(_args) do
    GenServer.start_link(__MODULE__, [], name: __MODULE__)
  end

  @impl true
  def init(_args) do
    # Create 10 games when the application starts with sequential IDs
    create_initial_games(10)
    {:ok, %{}}
  end

  defp create_initial_games(count) do
    Enum.each(1..count, fn i ->
      game_id = "game-#{i}"

      case GameManager.create_game_with_id(game_id) do
        {:ok, _game_id} ->
          :ok

        {:error, {:already_started, _pid}} ->
          # Game already exists, which is fine
          :ok

        {:error, reason} ->
          IO.puts("Failed to create initial game #{game_id}: #{inspect(reason)}")
      end
    end)
  end
end
