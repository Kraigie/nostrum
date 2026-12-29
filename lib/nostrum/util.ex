defmodule Nostrum.Util do
  @moduledoc """
  Utility functions
  """

  @gateway_url_key :nostrum_gateway_url

  alias Nostrum.{Api, Constants, Snowflake}
  alias Nostrum.Bot
  alias Nostrum.Shard
  alias Nostrum.Shard.Session
  alias Nostrum.Struct.WSState

  require Logger

  @doc """
  Returns the number of milliseconds since unix epoch.
  """
  @spec now() :: integer
  def now do
    DateTime.utc_now()
    |> DateTime.to_unix(:millisecond)
  end

  @doc """
  Returns the number of microseconds since unix epoch.
  """
  @spec usec_now() :: integer
  def usec_now do
    DateTime.utc_now()
    |> DateTime.to_unix(:microsecond)
  end

  @doc """
  Returns the current date as an ISO formatted string.
  """
  @spec now_iso() :: String.t()
  def now_iso do
    DateTime.utc_now()
    |> DateTime.to_iso8601()
  end

  @doc false
  def list_to_struct_list(list, struct) when is_list(list) do
    Enum.map(list, &struct.to_struct(&1))
  end

  def enum_to_struct(nil, _struct), do: nil
  def enum_to_struct(enum, struct) when is_list(enum), do: Enum.map(enum, &struct.to_struct(&1))

  def enum_to_struct(enum, struct) when is_map(enum) do
    for {k, v} <- enum, into: %{} do
      {k, struct.to_struct(v)}
    end
  end

  @doc false
  def bangify_find(to_bang, find, cache_name) do
    case to_bang do
      {:ok, res} ->
        res

      {:error} ->
        raise(Nostrum.Error.CacheError, finding: find, cache_name: cache_name)

      {:error, _other} ->
        raise(Nostrum.Error.CacheError, finding: find, cache_name: cache_name)
    end
  end

  @doc """
  Returns the gateway url and shard count for current websocket connections.

  If by chance no gateway connection has been made, will fetch the url to use and store it
  for future use.

  Raises `Nostrum.Error.ApiError` if Discord rejects the request, for example with
  status code `401` when the bot token is invalid.
  """
  @spec gateway() :: {String.t(), integer}
  def gateway do
    case :persistent_term.get(@gateway_url_key, nil) do
      nil -> get_new_gateway_url()
      result -> result
    end
  end

  defp get_new_gateway_url do
    handle_gateway_response(Api.request(:get, Constants.gateway_bot()))
  end

  @doc false
  # Public only so it can be tested without network access.
  #
  # Failed requests are raised as the `Nostrum.Error.ApiError` that the request
  # returned, so that callers can match on `%ApiError{status_code: 401}` to tell
  # a rejected token apart from other failures.
  @spec handle_gateway_response({:ok, String.t()} | Api.error()) :: {String.t(), integer}
  def handle_gateway_response({:error, %Nostrum.Error.ApiError{} = error}) do
    raise error
  end

  def handle_gateway_response({:ok, body}) do
    body = JSON.decode!(body)

    "wss://" <> url = body["url"]
    shards = if body["shards"], do: body["shards"], else: 1

    :persistent_term.put(@gateway_url_key, {url, shards})
    {url, shards}
  end

  @doc """
  Converts a map into an atom-keyed map.

  Given a map with variable type keys, returns the same map with all keys as `atoms`.
  To support maps keyed with integers (such as in Discord's interaction data),
  binaries that appear to be integers will be parsed as such.

  This function will attempt to convert keys to an existing atom, and if that fails will default to
  creating a new atom while displaying a warning. The idea here is that we should be able to see
  if any results from Discord are giving variable keys. Since we *will* define all
  types of objects returned by Discord, the amount of new atoms created *SHOULD* be 0. 👀
  """
  @spec safe_atom_map(term) :: term
  def safe_atom_map(term) do
    case term do
      # to handle the rare occasion that discord leaks a `:__struct__` key
      # rather than outright crashing, we'll just log a warning and continue
      %{__struct__: struct_name} ->
        Logger.warning(
          "Discord's gateway leaked a struct with name #{inspect(struct_name)}, please report this to the library maintainer"
        )

        term = Map.from_struct(term)
        for {key, value} <- term, into: %{}, do: {maybe_to_atom(key), safe_atom_map(value)}

      # if we have a regular map
      %{} ->
        for {key, value} <- term, into: %{}, do: {maybe_to_atom(key), safe_atom_map(value)}

      # if we have a non-empty list
      [_ | _] ->
        Enum.map(term, fn item -> safe_atom_map(item) end)

      _ ->
        term
    end
  end

  @doc """
  Attempts to convert a string to an atom.

  Binary `token`s that consist of digits are assumed to be snowflakes, and will
  be parsed as such.

  Some maps sent from Discord are integer-indexed, for these we just return the integer
  provided.

  If atom does not currently exist, will warn that we're doing an unsafe conversion.
  """
  @spec maybe_to_atom(atom | String.t() | integer) :: atom | integer
  def maybe_to_atom(token) when is_atom(token), do: token

  def maybe_to_atom(token) when is_integer(token), do: token

  # We include a check for zero in this overload for 0 in case we have an integer
  # indexed map, the variable is still named snowflake for brevity.
  def maybe_to_atom(<<head, _rest::binary>> = token) when head in ?0..?9 do
    case Integer.parse(token) do
      {snowflake, ""} ->
        snowflake

      _ ->
        :erlang.binary_to_atom(token)
    end
  end

  def maybe_to_atom(token) do
    String.to_existing_atom(token)
  rescue
    _ ->
      Logger.debug(fn -> "Converting string to non-existing atom: #{token}" end)
      String.to_atom(token)
  end

  @doc """
  Converts possibly nil ISO8601 timestamp to a `DateTime`.

  If a `DateTime` is provided, return it as-is.
  """
  @spec maybe_to_datetime(String.t() | nil | DateTime.t()) :: DateTime.t() | nil
  def maybe_to_datetime(nil) do
    nil
  end

  def maybe_to_datetime(%DateTime{} = dt) do
    dt
  end

  def maybe_to_datetime(stamp) do
    {:ok, casted, 0} = DateTime.from_iso8601(stamp)
    casted
  end

  @doc """
  Converts possibly nil ISO8601 timestamp to unix time.
  """
  @spec maybe_to_unixtime(String.t() | nil) :: pos_integer() | nil
  def maybe_to_unixtime(nil) do
    nil
  end

  def maybe_to_unixtime(stamp) do
    stamp
    |> maybe_to_datetime()
    |> DateTime.to_unix()
  end

  # Generic casting function
  @doc false
  @spec cast(term, module | {:list, term} | {:struct, term} | {:index, [term], term}) :: term
  def cast(value, type)
  def cast(nil, _type), do: nil

  def cast(values, {:list, type}) when is_list(values) do
    Enum.map(values, fn value ->
      cast(value, type)
    end)
  end

  # Handles the case where the given term is already indexed
  def cast(values, {:index, _index_by, _type}) when is_map(values), do: values

  def cast(values, {:index, index_by, type}) when is_list(values) do
    values
    |> Enum.into(%{}, &{&1 |> get_in(index_by) |> cast(Snowflake), cast(&1, type)})
  end

  def cast(value, {:struct, module}) when is_map(value) do
    module.to_struct(value)
  end

  def cast(value, module) do
    case module.cast(value) do
      {:ok, result} -> result
      _ -> value
    end
  end

  @doc """
  Updates a map with a new value if the key is present.
  Otherwise, returns the map unchanged.
  """
  @spec map_update_if_present(map(), term(), (term() -> term())) :: map()
  def map_update_if_present(map, key, fun) do
    case map do
      %{^key => value} ->
        new_value = fun.(value)
        Map.put(map, key, new_value)

      _ ->
        map
    end
  end

  @doc """
  Gets the latency of the shard connection from a `Nostrum.Struct.WSState.t()` struct.

  Returns the latency in milliseconds as an integer, returning nil if unknown.
  """
  @spec get_shard_latency(WSState.t()) :: non_neg_integer | nil
  def get_shard_latency(%WSState{last_heartbeat_ack: nil}), do: nil

  def get_shard_latency(%WSState{last_heartbeat_send: nil}), do: nil

  def get_shard_latency(%WSState{} = state) do
    latency = DateTime.diff(state.last_heartbeat_ack, state.last_heartbeat_send, :millisecond)
    max(0, latency + if(latency < 0, do: state.heartbeat_interval, else: 0))
  end

  @doc """
  Gets the latencies of all shard connections.

  Calls `get_shard_latency/1` on all shards and returns a map whose keys are
  shard nums and whose values are latencies in milliseconds.
  """
  @spec get_all_shard_latencies :: %{WSState.shard_num() => non_neg_integer | nil}
  def get_all_shard_latencies do
    Bot.fetch_bot_pid()
    |> get_child_pid(Nostrum.Shard.Supervisor)
    |> get_children_pids(Shard)
    |> Enum.map(&get_child_pid(&1, Session))
    |> Enum.map(&Session.get_ws_state/1)
    |> Enum.reduce(%{}, fn {_, s}, m -> Map.put(m, s.shard_num, get_shard_latency(s)) end)
  end

  @doc false
  @spec get_child_pid(Supervisor.supervisor(), term()) :: pid()
  def get_child_pid(supervisor, child_id) do
    supervisor
    |> Supervisor.which_children()
    |> Enum.find(fn {id, _pid, _type, mods} -> child_id in [id | mods] end)
    |> elem(1)
  end

  @doc false
  @spec get_children_pids(Supervisor.supervisor(), term()) :: [pid()]
  def get_children_pids(supervisor, child_module) do
    supervisor
    |> Supervisor.which_children()
    |> Enum.filter(fn {id, _pid, _type, mods} -> child_module in [id | mods] end)
    |> Enum.map(fn {_id, pid, _type, _mods} -> pid end)
  end

  @doc false
  def get_config(config, key, default) do
    Map.get_lazy(config, key, fn -> Application.get_env(:nostrum, key, default) end)
  end

  @doc """
  Helper function for converting a DateTime to a Snowflake.
  While allowing Snowflakes to be returned as-is and `:infinity`
  is also passed through as-is since it's used as a special value
  by some cache lookup functions to indicate no upper bound.
  """
  def timestamp_like_to_snowflake(:infinity), do: :infinity
  def timestamp_like_to_snowflake(snowflake) when is_integer(snowflake), do: snowflake

  def timestamp_like_to_snowflake(%DateTime{} = dt) do
    case Snowflake.from_datetime(dt) do
      {:ok, snowflake} -> snowflake
      # The date we got was before Discord's epoch, so we'll just treat it as 0
      :error -> 0
    end
  end

  @doc """
  Since we're being sacrilegious and converting strings to atoms from the WS, there will be some
  atoms that we see that aren't defined in any Discord structs. This method mainly serves as a
  means to define those atoms once so the user isn't warned about them in the
  `Nostrum.Util.maybe_to_atom/1` function when they are in fact harmless.

  The function is public to prevent it from being optimized out at compile time.
  """
  def unused_atoms do
    [
      :active,
      :animated,
      :app_permissions,
      :attachment_size_limits,
      :attachments,
      :audio,
      :audio_codec,
      :audio_ssrc,
      :authorizing_integration_owners,
      :burst,
      :channel_overrides,
      :channel_type,
      :command_type,
      :content,
      :content_scan_version,
      :content_type,
      :convert_emoticons,
      :detect_platform_accounts,
      :developer_mode,
      :edited_timestamp,
      :enable_tts_command,
      :encodings,
      :entitlement_sku_ids,
      :entitlements,
      :experiments,
      :friend_source_flags,
      :friend_sync,
      :guild_locale,
      :guild_positions,
      :height,
      :inline_attachment_media,
      :inline_embed_media,
      :interaction_metadata,
      :last_message_id,
      :locale,
      :max_bitrate,
      :media_session_id,
      :mention_everyone,
      :mention_roles,
      :mentions,
      :message_author_id,
      :message_display_compact,
      :message_notifications,
      :mobile_push,
      :modes,
      :muted,
      :pinned,
      :placeholder_version,
      :proxy_url,
      :recipients,
      :referenced_message,
      :render_embeds,
      :render_reactions,
      :require_colons,
      :restricted_guilds,
      :rid,
      :rtx_ssrc,
      :scale_resolution_down_by,
      :show_current_game,
      :suppress_everyone,
      :theme,
      :tts,
      :video,
      :video_codec,
      :video_ssrc,
      :visibility
    ]
  end

  if function_exported?(:proc_lib, :set_label, 1) do
    defdelegate set_process_label(term), to: :proc_lib, as: :set_label
  else
    def set_process_label(_term), do: :ok
  end
end
