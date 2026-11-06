(* Frame parsing against RFC 6455, over in-memory Lwt_io pipes. *)

open Lwt.Infix
open Websocket
module W = Websocket_lwt_unix
module Input_channel = Cohttp_lwt_unix.Private.Input_channel

let client_mode = W.Client (fun n -> String.make n '\x5a')

(* Feed [bytes] to a reader in [mode]; return what it parsed (or raised) and
   the bytes it wrote back to the peer. *)
let read_one ?max_len mode bytes =
  let ic =
    Input_channel.create
      (Lwt_io.of_bytes ~mode:Lwt_io.input (Lwt_bytes.of_string bytes))
  in
  let written = Buffer.create 16 in
  let oc =
    Lwt_io.make ~mode:Lwt_io.output (fun b off len ->
        Buffer.add_string written
          (Lwt_bytes.to_string (Lwt_bytes.proxy b off len));
        Lwt.return len)
  in
  Lwt_result.catch (fun () -> W.make_read_frame ?max_len ~mode ic oc ())
  >>= fun res ->
  Lwt_io.flush oc >|= fun () -> (res, Buffer.contents written)

let encode mode fr =
  let buf = Buffer.create 128 in
  W.write_frame_to_buf ~mode buf fr;
  Buffer.contents buf

(* A raw frame header byte pair plus the rest, for frames the encoder refuses
   to produce. *)
let raw b0 b1 rest =
  String.make 1 (Char.chr b0) ^ String.make 1 (Char.chr b1) ^ rest

let mask4 = "\x00\x00\x00\x00"
let close_1002 = "\x88\x02\x03\xea"
let failures = ref 0

let check name cond =
  if not cond then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)
  else Printf.printf "ok   %s\n%!" name

let expect_frame name mode bytes f =
  read_one mode bytes >|= function
  | Ok fr, _ -> check name (f fr)
  | Error e, _ -> check (name ^ ": " ^ Printexc.to_string e) false

let expect_protocol_error ?(closes = true) name mode bytes =
  read_one mode bytes >|= function
  | Error (Protocol_error _), written ->
      check name ((not closes) || written = close_1002)
  | Error e, _ -> check (name ^ ": unexpected " ^ Printexc.to_string e) false
  | Ok _, _ -> check (name ^ ": accepted") false

let roundtrip name ~writer ~reader content =
  let fr = Frame.create ~opcode:Frame.Opcode.Binary ~content () in
  expect_frame name reader (encode writer fr) (fun got ->
      got.Frame.content = content && got.opcode = Frame.Opcode.Binary)

let tests () =
  roundtrip "client -> server, short" ~writer:client_mode ~reader:W.Server
    "hello"
  >>= fun () ->
  roundtrip "client -> server, 16-bit length" ~writer:client_mode
    ~reader:W.Server (String.make 300 'a')
  >>= fun () ->
  roundtrip "server -> client, 64-bit length" ~writer:W.Server
    ~reader:client_mode (String.make 70_000 'b')
  >>= fun () ->
  expect_protocol_error "server rejects an unmasked frame" W.Server
    (raw 0x81 0x02 "hi")
  >>= fun () ->
  (* A client writes masked close frames. *)
  ( read_one client_mode (raw 0x81 0x82 (mask4 ^ "hi")) >|= function
    | Error (Protocol_error _), written ->
        check "client rejects a masked frame"
          (String.length written = 8 && String.sub written 0 2 = "\x88\x82")
    | _ -> check "client rejects a masked frame" false )
  >>= fun () ->
  expect_protocol_error "reserved data opcode" W.Server (raw 0x83 0x80 mask4)
  >>= fun () ->
  expect_protocol_error "reserved control opcode" W.Server (raw 0x8b 0x80 mask4)
  >>= fun () ->
  expect_protocol_error "fragmented ping" W.Server (raw 0x09 0x80 mask4)
  >>= fun () ->
  expect_protocol_error "ping over 125 bytes" W.Server
    (raw 0x89 0xfe ("\x00\x7e" ^ mask4 ^ String.make 126 'x'))
  >>= fun () ->
  expect_protocol_error "64-bit length with the high bit set" W.Server
    (raw 0x82 0xff ("\x80\x00\x00\x00\x00\x00\x00\x01" ^ mask4 ^ "x"))
  >>= fun () ->
  expect_protocol_error "close with a one-byte payload" W.Server
    (raw 0x88 0x81 (mask4 ^ "\x03"))
  >>= fun () ->
  expect_protocol_error "rsv bits without an extension" W.Server
    (raw 0xc1 0x80 mask4)
  >>= fun () ->
  ( read_one ~max_len:10 W.Server (raw 0x82 0x8b (mask4 ^ String.make 11 'x'))
  >|= function
    | Error (Protocol_error _), written ->
        check "frame over max_len fails with 1009" (written = "\x88\x02\x03\xf1")
    | _ -> check "frame over max_len fails with 1009" false )
  >>= fun () ->
  ( read_one ~max_len:10 W.Server (raw 0x82 0x8a (mask4 ^ String.make 10 'x'))
  >|= function
    | Ok fr, _ ->
        check "frame at max_len passes" (String.length fr.Frame.content = 10)
    | _ -> check "frame at max_len passes" false )
  >>= fun () ->
  expect_frame "first fragment passes through" W.Server
    (raw 0x01 0x81 (mask4 ^ "a"))
    (fun fr -> (not fr.Frame.final) && fr.opcode = Frame.Opcode.Text)
  >>= fun () ->
  expect_frame "empty close is accepted" W.Server (raw 0x88 0x80 mask4)
    (fun fr -> fr.Frame.opcode = Frame.Opcode.Close)
  >>= fun () ->
  let req headers =
    Cohttp.Request.make
      ~headers:(Cohttp.Header.of_list headers)
      (Uri.of_string "/")
  in
  (* [Request.make] always adds a host header; take it off again. *)
  let no_host =
    let r = req [ ("origin", "http://a.example") ] in
    { r with headers = Cohttp.Header.remove r.headers "host" }
  in
  check "missing host header is refused" (not (check_origin_with_host no_host));
  check "matching origin is accepted"
    (check_origin_with_host
       (req [ ("host", "a.example:8080"); ("origin", "http://a.example") ]));
  Lwt.return_unit

let () =
  Lwt_main.run (tests ());
  if !failures > 0 then exit 1
