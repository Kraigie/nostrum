defmodule Nostrum.Voice.Audio do
  @moduledoc false

  alias Nostrum.Error.VoiceError
  alias Nostrum.Struct.VoiceState
  alias Nostrum.Util
  alias Nostrum.Voice
  alias Nostrum.Voice.Crypto
  alias Nostrum.Voice.Opus
  alias Nostrum.Voice.Ports

  # Default value
  @frames_per_burst 10
  @audio_timeout 20_000

  # Executables
  @ffmpeg "ffmpeg"
  @ytdl "youtube-dl"
  @streamlink "streamlink"

  @ytdl_args ["-f", "bestaudio", "-o", "-", "-q", "--no-warnings"]

  def ffmpeg_executable(conf \\ %{}), do: Util.get_config(conf, :ffmpeg, @ffmpeg)
  def youtubedl_executable(conf \\ %{}), do: Util.get_config(conf, :youtubedl, @ytdl)
  def youtubedl_args(conf \\ %{}), do: Util.get_config(conf, :youtubedl_args, @ytdl_args)
  def streamlink_executable(conf \\ %{}), do: Util.get_config(conf, :streamlink, @streamlink)

  # How many consecutive packets to send before resting
  defp frames_per_burst(conf),
    do: Util.get_config(conf, :audio_frames_per_burst, @frames_per_burst)

  # Initial audio timeout in milliseconds
  defp audio_timeout(conf), do: Util.get_config(conf, :audio_timeout, @audio_timeout)

  def rtp_header(%VoiceState{} = voice) do
    <<
      0x80::8,
      0x78::8,
      voice.rtp_sequence::16,
      voice.rtp_timestamp::32,
      voice.ssrc::32
    >>
  end

  def open_udp do
    {:ok, socket} =
      :gen_udp.open(0, [
        :binary,
        {:active, false},
        {:reuseaddr, true}
      ])

    socket
  end

  def get_rtp_packet(%VoiceState{udp_socket: socket, dave_session: dave} = v, ssrc_map) do
    {:ok, {_ip, _port, payload}} = :gen_udp.recv(socket, 1024)

    case payload do
      # Skip RTCP packets
      <<2::2, _p::1, 1::5, pt::8, _rest::binary>> when pt in 192..223 ->
        get_rtp_packet(v, ssrc_map)

      <<header::bytes-size(12), _::binary>> = data ->
        with <<_::64, ssrc::integer-32>> <- header,
             <<_, _::binary>> = no_hed <- Crypto.decrypt(v, data),
             <<_, _::binary>> = no_ext <- Opus.strip_rtp_ext(no_hed),
             <<_, _::binary>> = no_pad <- Opus.strip_rtp_padding(no_ext, header),
             <<_, _::binary>> = opus <- Crypto.dave_decrypt(no_pad, dave, ssrc_map[ssrc]) do
          rtp_ext = binary_part(no_hed, 0, byte_size(no_hed) - byte_size(no_ext))
          rtp_pad = binary_part(no_ext, byte_size(no_pad), byte_size(no_ext) - byte_size(no_pad))
          {header, rtp_ext, opus, rtp_pad}
        else
          _empty_or_error -> get_rtp_packet(v, ssrc_map)
        end
    end
  end

  def get_unique_rtp_packets(v, ssrc_map, num), do: unique_rtp(v, ssrc_map, num, [], MapSet.new())

  def unique_rtp(_v, _ssrc_map, 0, packets, _set), do: Enum.reverse(packets)

  def unique_rtp(v, ssrc_map, num_remaining, packets, set) do
    packet = get_rtp_packet(v, ssrc_map)

    # Check for and remove duplicate RTP packets
    if MapSet.member?(set, packet) do
      # Duplicate was found
      unique_rtp(v, ssrc_map, num_remaining, packets, set)
    else
      unique_rtp(v, ssrc_map, num_remaining - 1, [packet | packets], MapSet.put(set, packet))
    end
  end

  def start_player(voice, conf) do
    take_nap(0, conf)
    player_loop(voice, _init? = true, conf)
  end

  def resume_player(voice, conf) do
    player_loop(voice, _init? = false, conf)
  end

  def player_loop(voice, init?, conf) do
    t1 = Util.usec_now()
    voice = try_send_data(voice, init?, conf)
    t2 = Util.usec_now()

    take_nap(t2 - t1, conf)

    player_loop(voice, false, conf)
  end

  def take_nap(diff, conf) do
    (Opus.usec_per_frame() * frames_per_burst(conf) - diff)
    |> div(1_000)
    |> max(0)
    |> Process.sleep()
  end

  def get_source(%VoiceState{ffmpeg_proc: nil, raw_audio: raw_audio}), do: raw_audio

  def get_source(%VoiceState{ffmpeg_proc: ffmpeg_proc}), do: Ports.get_stream(ffmpeg_proc)

  def try_send_data(%VoiceState{} = voice, init?, conf) do
    wait = if(init?, do: audio_timeout(conf), else: 500)
    {:ok, watchdog} = :timer.apply_after(wait, __MODULE__, :on_stall, [voice, self()])

    {voice, done} =
      voice
      |> get_source()
      |> Enum.take(frames_per_burst(conf))
      |> send_frames(voice, conf)

    {:ok, :cancel} = :timer.cancel(watchdog)

    if done,
      do: on_complete(voice, init?),
      else: voice
  end

  def try_send_data(_, _, _), do: :ok

  def send_frames(frames, %VoiceState{} = voice, conf \\ %{}) do
    voice =
      Enum.reduce(frames, voice, fn f, v ->
        :ok =
          :gen_udp.send(
            v.udp_socket,
            v.ip |> ip_to_tuple(),
            v.port,
            Crypto.encrypt(v, f)
          )

        %{
          v
          | rtp_sequence: v.rtp_sequence + 1,
            rtp_timestamp: v.rtp_timestamp + Opus.samples_per_frame()
        }
      end)

    {Voice.update_voice(voice,
       rtp_sequence: voice.rtp_sequence,
       rtp_timestamp: voice.rtp_timestamp,
       # If using raw audio and it isn't stateful, update its state manually
       raw_audio:
         if not is_nil(voice.raw_audio) and not voice.raw_stateful do
           Enum.slice(voice.raw_audio, frames_per_burst(conf)..-1//1)
         else
           voice.raw_audio
         end
     ), length(frames) < frames_per_burst(conf)}
  end

  def spawn_youtubedl(url, conf \\ %{}) do
    res = Ports.execute(youtubedl_executable(conf), youtubedl_args(conf) ++ [url])

    case res do
      {:error, reason} ->
        raise(VoiceError, reason: reason, executable: @ytdl)

      {:ok, pid} ->
        pid
    end
  end

  def spawn_streamlink(url, conf \\ %{}) do
    res =
      Ports.execute(
        streamlink_executable(conf),
        [
          ["--stdout"],
          ["--quiet"],
          ["--default-stream", "best"],
          ["--url", url]
        ]
        |> List.flatten()
      )

    case res do
      {:error, reason} ->
        raise(VoiceError, reason: reason, executable: @streamlink)

      {:ok, pid} ->
        pid
    end
  end

  def spawn_ffmpeg(input, type \\ :url, options \\ [], conf \\ %{}) do
    {input_url, stdin} =
      case type do
        :url ->
          {input, nil}

        :pipe ->
          {"pipe:0", input}

        :ytdl ->
          {"pipe:0", spawn_youtubedl(input, conf)}

        :stream ->
          {"pipe:0", spawn_streamlink(input, conf)}
      end

    res =
      Ports.execute(
        ffmpeg_executable(conf),
        [
          ffmpeg_options(options, input_url),
          ["-ac", "2"],
          ["-ar", "48000"],
          ["-f", "data"],
          ["-map", "0:a"],
          ["-acodec", "libopus"],
          ["-loglevel", "quiet"],
          ["pipe:1"]
        ]
        |> List.flatten(),
        stdin
      )

    case res do
      {:error, reason} ->
        raise(VoiceError, reason: reason, executable: @ffmpeg)

      {:ok, pid} ->
        pid
    end
  end

  def ffmpeg_options(options, input_url) do
    # Volume
    vol_opt =
      case Keyword.get(options, :volume) do
        val when is_number(val) -> [filter: "volume=#{val}"]
        _ -> []
      end

    [
      # Start position
      case Keyword.get(options, :start_pos) do
        nil -> []
        val -> ["-ss", val]
      end,

      # Duration
      case Keyword.get(options, :duration) do
        nil -> []
        val -> ["-t", val]
      end,

      # Realtime Processing
      if(Keyword.get(options, :realtime, true), do: ["-re"], else: []),

      # Input URL
      ["-i", input_url],

      # Filters
      case Keyword.get_values(options ++ vol_opt, :filter) do
        [] -> []
        val -> ["-af", Enum.join(val, ", ")]
      end
    ]
  end

  def on_stall(%VoiceState{ffmpeg_proc: ffmpeg}, player) do
    if Process.alive?(player) and is_pid(ffmpeg), do: Ports.close(ffmpeg)
  end

  # Allow to exit here
  @dialyzer {:nowarn_function, on_complete: 2}
  def on_complete(%VoiceState{} = voice, timed_out) do
    voice = Voice.update_voice(voice, ffmpeg_proc: nil, raw_audio: nil)
    Opus.generate_silence(5) |> send_frames(voice)
    Voice.set_speaking(voice, false, timed_out)
    exit(:normal)
  end

  @doc """
  Because UDP is connectionless, we must discover our machine's external
  IP and port used to communicate via the UDP socket to inform the discord
  voice server where to send incoming voice data. This is a bot library, so
  it's unlikely it will be listening to any incoming voice data, but it's
  here for completeness/correctness.
  """
  def discover_ip(socket, ip, port, ssrc) do
    ip_tuple = ip_to_tuple(ip)

    req_packet =
      <<
        # '1' for request
        1::16,
        # length of rest
        70::16,
        ssrc::32
      >> <>
        (ip |> String.pad_trailing(64, <<0>>)) <>
        <<port::16>>

    :ok = :gen_udp.send(socket, ip_tuple, port, req_packet)
    {:ok, res_packet} = :gen_udp.recv(socket, 74)

    {
      ^ip_tuple,
      ^port,
      <<
        2::16,
        70::16,
        ^ssrc::32,
        my_ip::bitstring-size(512),
        my_port::16
      >>
    } = res_packet

    my_ip = my_ip |> String.trim(<<0>>)
    {my_ip, my_port}
  end

  defp ip_to_tuple(ip) do
    {:ok, ip_tuple} =
      ip
      |> String.to_charlist()
      |> :inet_parse.address()

    ip_tuple
  end
end
