defmodule Tarabish.Repo do
  use Ecto.Repo,
    otp_app: :tarabish,
    adapter: Ecto.Adapters.SQLite3
end
