defmodule TarabishWeb.PageController do
  use TarabishWeb, :controller

  def home(conn, _params) do
    redirect(conn, to: "/games")
  end
end
