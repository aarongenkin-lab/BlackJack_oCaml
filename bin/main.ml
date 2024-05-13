let host_ip =
  if Array.length Sys.argv < 4 then
    failwith
      "Usage: dune exec bin/main.exe <server | client> <ip> <port> ?<username>\n"
  else Unix.inet_addr_of_string Sys.argv.(2)

let host_port = int_of_string Sys.argv.(3)
let username = if Array.length Sys.argv > 4 then Sys.argv.(4) else "anon"

type cli = {
  addr : Unix.sockaddr;
  ic : Lwt_io.input_channel;
  oc : Lwt_io.output_channel;
}

let users : cli list ref = ref []

(** [string_of_sockaddr] converts a [Unix.sockaddr] into a [string]*)
let string_of_sockaddr = function
  | Unix.ADDR_UNIX s -> s
  | ADDR_INET (ip, port) ->
      Printf.sprintf "%s:%d" (Unix.string_of_inet_addr ip) port

(** [rm_lst x lst] removes [x] from [lst]*)
let rm_lst x lst = List.filter (fun y -> if x = y then false else true) lst

let rm_user x lst =
  List.filter (fun y -> if x = y.addr then false else true) lst

(*I'm pretty sure that this isn't necessary anymore but I'm afraid touching it
  is gonna break something*)
let line_in ic = try Lwt_io.read_line ic with _ -> Lwt.return ":dc"

(**[broadcast user_lst fmsg] prints [fmsg] to the out_channels of every user in
   [user_lst]*)
let rec broadcast user_lst fmsg =
  match user_lst with
  | h :: t ->
      (*let%lwt () = Lwt_io.printl ("broadcasting to " ^ string_of_sockaddr
        h.addr) in*)
      let%lwt () = Lwt_io.fprintl h.oc fmsg in
      let%lwt () = Lwt_io.flush h.oc in
      broadcast t fmsg
  | [] -> Lwt.return ()

(**[dc_handler addr un] Prints the disconnect message for user [un] with address [addr]
    and removes them from the users list]*)
let dc_handler addr un =
  let%lwt () =
    Lwt_io.printl (un ^ " (" ^ string_of_sockaddr addr ^ ") has disconnected")
  in
  users := rm_user addr !users;
  let%lwt () = broadcast !users (un ^ " has left the chat") in
  Lwt.return ()

(**[ch_loop addr ic oc un] is the portion of the client handler which loops
   indefinitely. It monitors for input from clients and broadcasts it to every
   other client Upon reaching the eof of the client's [ic], that client is
   removed from the users list*)
let rec ch_loop addr ic oc (un : string) =
  let%lwt msg = Lwt.catch (fun () -> line_in ic) (fun _ -> Lwt.return ":dc") in
  if msg = ":dc" then dc_handler addr un
  else
    let fmsg = "*" ^ un ^ " says* " ^ msg in
    let%lwt () = Lwt_io.printl fmsg in
    let%lwt () = broadcast !users fmsg in
    let%lwt () = Lwt_io.printl "Message received from" in
    let%lwt () = Lwt_io.printl (string_of_sockaddr addr) in
    let%lwt () = Lwt_io.flush oc in
    ch_loop addr ic oc un

(**[print_lst] prints the given list of [Unix.sockaddr]*)
let rec print_lst = function
  | h :: t ->
      print_endline (string_of_sockaddr h.addr);
      print_lst t
  | [] -> ()

(**[client_handler client_socket_adress (client_in, client_out)] handles initial
   connection of a client and prints the join message*)
let client_handler (client_socket_address : Unix.sockaddr)
    (client_in, client_out) =
  users :=
    { addr = client_socket_address; ic = client_in; oc = client_out } :: !users;
  print_endline "current user list:";
  print_lst !users;
  let%lwt un = Lwt_io.read_line client_in in
  let%lwt () =
    Lwt_io.printl
      ("I got a connection from " ^ string_of_sockaddr client_socket_address)
  in
  let%lwt () = Lwt_io.printl (un ^ " has joined the chat") in
  let%lwt () = broadcast !users (un ^ " has joined the chat") in
  try ch_loop client_socket_address client_in client_out un
  with _ -> Lwt.return ()

(**[run_server ()] initializes a server*)
let run_server () =
  let server () =
    let%lwt () = Lwt_io.printl "I am the server." in
    let%lwt running_server =
      Lwt_io.establish_server_with_client_address
        (Unix.ADDR_INET (host_ip, host_port))
        client_handler
    in
    let (never_resolved : unit Lwt.t), _unused_resolver = Lwt.wait () in
    never_resolved
  in
  Lwt_main.run (server ())

(**[c_receive_loop ic] continuously checks for input from [ic]*)
let rec c_receive_loop ic =
  let%lwt fmsg = Lwt.catch (fun () -> line_in ic) (fun _ -> Lwt.return ":dc") in
  if fmsg = ":dc" then Lwt.return ()
  else (
    print_endline fmsg;
    c_receive_loop ic)

(**[c_send_loop ic oc] prints client inputs to the server's [oc] indefinitely*)
let c_send_loop ic oc =
  let%lwt msg = Lwt_io.read_line Lwt_io.stdin in
  let%lwt () = Lwt_io.fprintl oc msg in
  let%lwt () = Lwt_io.flush oc in
  Lwt.return ()

(**[run_client ()] initializes a client*)
let run_client () =
  let client () =
    let%lwt server_in, server_out =
      Lwt_io.open_connection (Unix.ADDR_INET (host_ip, host_port))
    in
    let%lwt () = Lwt_io.fprintl server_out username in
    let%lwt () = Lwt_io.flush server_out in
    Lwt.return (server_in, server_out)
  in
  let channels = Lwt_main.run (client ()) in
  let ic = fst channels in
  let oc = snd channels in
  let rec loop () =
    let sender = c_send_loop ic oc in
    let receiver = c_receive_loop ic in
    Lwt_main.run (Lwt.pick [ sender; receiver ]);
    loop ()
  in
  loop ()

(*test to make sure [c_receive_loop] works*)
let run_receiver () =
  let receiver () =
    let%lwt () = Lwt_io.printl "I am a test receiver" in
    let%lwt server_in, server_out =
      Lwt_io.open_connection (Unix.ADDR_INET (host_ip, host_port))
    in
    let%lwt () = Lwt_io.fprintl server_out username in
    let%lwt () = Lwt_io.flush server_out in
    c_receive_loop server_in
  in
  Lwt_main.run (receiver ())

let _ =
  let print_usage () =
    Printf.printf "Usage: %s <server | client> <ip> <port> ?<username>\n"
      Sys.argv.(0)
  in
  if Array.length Sys.argv < 4 then print_usage ()
  else
    match Sys.argv.(1) with
    | "server" -> run_server ()
    | "client" -> run_client ()
    | "test_receive" -> run_receiver ()
    | _ -> print_usage ()