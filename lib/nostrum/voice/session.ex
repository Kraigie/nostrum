defmodule Nostrum.Voice.Session do
  @moduledoc false

  alias Nostrum.Bot
  alias Nostrum.Cache.GuildCache
  alias Nostrum.Constants
  alias Nostrum.Shard.Dispatch
  alias Nostrum.Struct.VoiceState
  alias Nostrum.Struct.VoiceWSState
  alias Nostrum.Voice
  alias Nostrum.Voice.Crypto
  alias Nostrum.Voice.Event
  alias Nostrum.Voice.Opus
  alias Nostrum.Voice.Payload

  require Logger

  use GenServer

  @gateway_qs "/?v=8"

  @timeout_connect 10_000

  @timeout_ws_upgrade 10_000

  def start_link(%VoiceState{} = vs, %{} = bot_options) do
    GenServer.start_link(__MODULE__, {vs, bot_options})
  end

  def init(args) do
    {:ok, nil, {:continue, args}}
  end

  def handle_continue(
        {%VoiceState{channel_id: channel_id, guild_id: guild_id} = voice,
         %{name: bot_name} = bot_options},
        _init_state
      ) do
    Bot.set_bot_name(bot_name)

    case GuildCache.get(guild_id) do
      {:ok, %{name: guild_name, channels: %{^channel_id => %{name: channel_name}}}} ->
        Logger.metadata(
          guild: ~s|"#{guild_name}"|,
          channel: ~s|"#{channel_name}"|,
          bot: bot_name
        )

      _error ->
        Logger.metadata(guild: guild_id, channel: channel_id, bot: bot_options.name)
    end

    %URI{host: host, port: port, path: path} = URI.parse("//#{voice.gateway}")

    gun_opts = %{
      protocols: [:http],
      retry: 1_000_000_000,
      transport: :tls,
      tls_opts: Constants.gun_tls_opts()
    }

    {:ok, worker} = :gun.open(:binary.bin_to_list(host), port, gun_opts)

    {:ok, :http} = :gun.await_up(worker, @timeout_connect)
    stream = :gun.ws_upgrade(worker, "#{path}#{@gateway_qs}")
    {:upgrade, ["websocket"], _} = :gun.await(worker, stream, @timeout_ws_upgrade)

    state = %VoiceWSState{
      conn_pid: self(),
      voice_pid: voice.voice_pid,
      conn: worker,
      guild_id: voice.guild_id,
      channel_id: voice.channel_id,
      ssrc_map: Map.new(),
      pending_transitions: Map.new(),
      connected_clients: MapSet.new(),
      session: voice.session,
      token: voice.token,
      gateway: voice.gateway,
      seq: -1,
      stream: stream,
      last_heartbeat_ack: DateTime.utc_now(),
      heartbeat_ack: true,
      bot_options: bot_options
    }

    Logger.debug(fn -> "Voice Websocket connection up on worker #{inspect(worker)}" end)
    Voice.update_voice_async(voice, session_pid: self())
    {:noreply, state}
  end

  def get_ws_state(pid) do
    GenServer.call(pid, :ws_state)
  end

  def close_connection(pid) do
    GenServer.cast(pid, :close)
  end

  def set_speaking(pid, speaking, timed_out \\ false) do
    GenServer.cast(pid, {:speaking, speaking, timed_out})
  end

  def on_voice_ready(pid) do
    GenServer.cast(pid, :voice_ready)
  end

  defp handle_gateway_event(payload, state, stream) do
    case Event.handle(payload, state) do
      {new_state, <<op_code, _rest::binary>> = reply} when op_code in 25..30 ->
        :ok = :gun.ws_send(state.conn, stream, {:binary, reply})
        {:noreply, new_state}

      {new_state, reply} ->
        :ok = :gun.ws_send(state.conn, stream, {:text, reply})
        {:noreply, new_state}

      new_state ->
        {:noreply, new_state}
    end
  end

  def handle_info({:gun_ws, _worker, stream, {:binary, <<seq::big-16, op::8, d::binary>>}}, state) do
    payload = %{"seq" => seq, "op" => op, "d" => d}
    handle_gateway_event(payload, state, stream)
  end

  def handle_info({:gun_ws, _worker, stream, {:text, frame}}, state) do
    frame
    |> JSON.decode!()
    |> handle_gateway_event(state, stream)
  end

  def handle_info({:gun_ws, _conn, _stream, :close}, state) do
    Logger.info("Voice websocket closed (unknown reason)")
    {:noreply, state}
  end

  def handle_info({:gun_ws, _conn, _stream, {:close, errno, reason}}, state) do
    Logger.info("Voice websocket closed (errno #{errno}, reason #{inspect(reason)})")

    # If we received an errno of 4006, session is no longer valid, so we must get a new session.
    if errno == 4006 do
      {:stop, {:shutdown, :restart}, state}
    else
      {:noreply, state}
    end
  end

  def handle_info(
        {:gun_down, _conn, _proto, _reason, _killed_streams},
        state
      ) do
    # Try to cancel the internal timer, but
    # do not explode if it was already cancelled.
    _cancel_result = :timer.cancel(state.heartbeat_ref)
    {:noreply, state}
  end

  def handle_info({:gun_up, worker, _proto}, state) do
    %URI{path: path} = URI.parse("//#{state.gateway}")
    stream = :gun.ws_upgrade(worker, "#{path}#{@gateway_qs}")
    {:upgrade, ["websocket"], _} = :gun.await(worker, stream, @timeout_ws_upgrade)
    Logger.warning("Reconnected after connection broke")
    {:noreply, %{state | heartbeat_ack: true}}
  end

  def handle_info({:udp, _erl_port, _ip, _port, packet}, state) do
    case packet do
      # Skip RTCP packets
      <<2::2, _p::1, 1::5, pt::8, _rest::binary>> when pt in 192..223 ->
        :noop

      <<header::bytes-size(12), _::binary>> = data ->
        <<_::16, seq::integer-16, time::integer-32, ssrc::integer-32>> = header

        state
        |> Crypto.decrypt(data)
        |> Opus.strip_rtp_ext()
        |> Opus.strip_rtp_padding(header)
        |> Crypto.dave_decrypt(state.dave_session, state.ssrc_map[ssrc])
        |> then(fn
          opus when byte_size(opus) > 0 ->
            incoming_packet = Payload.voice_incoming_packet({{seq, time, ssrc}, opus})
            Dispatch.handle(incoming_packet, state)

          _empty_or_error ->
            :noop
        end)
    end

    {:noreply, state}
  rescue
    error ->
      Logger.warning("Received bad voice packet in guild_id #{state.guild_id}: #{inspect(error)}")

      {:noreply, state}
  end

  def handle_cast(:heartbeat, %{heartbeat_ack: false, heartbeat_ref: timer_ref} = state) do
    Logger.warning("heartbeat_ack not received in time, disconnecting")
    {:ok, :cancel} = :timer.cancel(timer_ref)
    :gun.ws_send(state.conn, state.stream, :close)
    {:noreply, state}
  end

  def handle_cast(:heartbeat, state) do
    {:ok, ref} =
      :timer.apply_after(state.heartbeat_interval |> trunc, :gen_server, :cast, [
        state.conn_pid,
        :heartbeat
      ])

    :ok = :gun.ws_send(state.conn, state.stream, {:text, Payload.heartbeat(state)})

    {:noreply,
     %{state | heartbeat_ref: ref, heartbeat_ack: false, last_heartbeat_send: DateTime.utc_now()}}
  end

  def handle_cast(:voice_ready, state) do
    voice = Voice.get_voice(state.voice_pid, state.guild_id)
    voice_ready = Payload.voice_ready(voice)

    Dispatch.handle(voice_ready, state)

    {:noreply, state}
  end

  def handle_cast({:speaking, speaking, timed_out}, state) do
    voice = Voice.update_voice(state.voice_pid, state.guild_id, speaking: speaking)
    speaking_update = Payload.voice_speaking_update(voice, timed_out)
    payload = Payload.speaking(voice)

    Dispatch.handle(speaking_update, state)

    :ok = :gun.ws_send(state.conn, state.stream, {:text, payload})
    {:noreply, state}
  end

  def handle_cast(:close, state) do
    {:stop, {:shutdown, :close}, state}
  end

  def handle_call(:ws_state, _from, state) do
    {:reply, state, state}
  end

  def terminate({:shutdown, :restart}, state) do
    :gun.close(state.conn)
    restart_session_async(state)
  end

  def terminate({:shutdown, :close}, state) do
    :gun.close(state.conn)
  end

  def code_change(_old_vsn, state, _extra) do
    {:ok, state}
  end

  def restart_session_async(state) do
    spawn(fn ->
      Process.monitor(state.conn_pid)

      %VoiceState{} = voice = Voice.get_voice(state.voice_pid, state.guild_id)

      receive do
        _ -> Voice.restart_session(voice)
      end
    end)
  end
end
