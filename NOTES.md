

To generate this skeleton:

```
mix archive.install hex phx_new
mix phx.new "tarabish" --database sqlite3 --install --from-elixir-install
```

Output

```
We are almost there! The following steps are missing:

    $ cd tarabish

Then configure your database in config/dev.exs and run:

    $ mix ecto.create

Start your Phoenix app with:

    $ mix phx.server

You can also run your app inside IEx (Interactive Elixir) as:

    $ iex -S mix phx.server
```

Directions between express script and docs differ. Trying:

```
mix setup
mix phx.server --open
```
