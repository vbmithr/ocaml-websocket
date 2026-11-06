(*
 * Copyright (c) 2012-2018 Vincent Bernardoff <vb@luminar.eu.org>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *
 *)

(** This module implements a websocket client and server library in the spirit
    of the otherwise similar TCP functions of the [Lwt_io] module. The websocket
    protocol add message framing in addition of simple TCP communication, and
    this library implement framing and unframing of messages. *)

include
  Websocket.S
    with type 'a IO.t := 'a Cohttp_lwt_unix.Private.IO.t
     and type IO.ic := Cohttp_lwt_unix.Private.IO.ic
     and type IO.oc := Cohttp_lwt_unix.Private.IO.oc

type conn

val read : conn -> Websocket.Frame.t Lwt.t
val write : conn -> Websocket.Frame.t -> unit Lwt.t

val close_transport : conn -> unit Lwt.t
(** [close_transport conn] closes the underlying transport. You have to manage
    the connection state (ie. send close frames, etc.) yourself. *)

val connect :
  ?extra_headers:Cohttp.Header.t ->
  ?max_frame_length:int ->
  ?random_string:(int -> string) ->
  ?ctx:Conduit_lwt_unix.ctx ->
  ?buf:Buffer.t ->
  Conduit_lwt_unix.client ->
  Uri.t ->
  conn Lwt.t
(** [connect client uri] performs the opening handshake and returns the
    connection. A frame from the server whose payload is longer than
    [max_frame_length] fails the connection with 1009. [random_string] draws the
    handshake nonce and the frame masking keys; it defaults to
    {!Websocket.Rng.init}, which reads Mirage_crypto_rng's default generator:
    the application has to set one up first, for instance with
    [Mirage_crypto_rng_unix.use_default ()]. *)

val establish_server :
  ?max_frame_length:int ->
  ?read_buf:Buffer.t ->
  ?write_buf:Buffer.t ->
  ?timeout:int ->
  ?stop:unit Lwt.t ->
  ?on_exn:(exn -> unit) ->
  ?check_request:(Cohttp.Request.t -> bool) ->
  ?ctx:Conduit_lwt_unix.ctx ->
  mode:Conduit_lwt_unix.server ->
  (Connected_client.t -> unit Lwt.t) ->
  unit Lwt.t
(** A frame from a client whose payload is longer than [max_frame_length] fails
    the connection with 1009. [on_exn] receives the exceptions raised while
    serving a connection, including those of the handler; it defaults to logging
    them, and the server keeps running. [check_request] is called before the
    http upgrade. If it returns false, or the request is not a websocket
    upgrade, the connection is answered with a "403 Forbidden" response. It
    defaults to {!check_origin_with_host} *)

(** {2 Convenience functions} *)

val mk_frame_stream :
  (unit -> Websocket.Frame.t Lwt.t) -> Websocket.Frame.t Lwt_stream.t
(** [mk_frame_stream f] is a stream build from [f], which role is to receive the
    frames that will form the stream. When a Close frame is received, the stream
    will be closed. *)

val establish_standard_server :
  ?max_frame_length:int ->
  ?read_buf:Buffer.t ->
  ?write_buf:Buffer.t ->
  ?timeout:int ->
  ?stop:unit Lwt.t ->
  ?on_exn:(exn -> unit) ->
  ?check_request:(Cohttp.Request.t -> bool) ->
  ?ctx:Conduit_lwt_unix.ctx ->
  mode:Conduit_lwt_unix.server ->
  (Connected_client.t -> unit Lwt.t) ->
  unit Lwt.t
(** [establish_standard_server] is like {!establish_server} but with automatic
    handling of some frames:

    - A Pong frame is sent in response to a Ping frame,
    - a Close frame is sent in response to a Close frame.

    All frames are then passed to the frame handling function. *)
