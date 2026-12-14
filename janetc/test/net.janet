# TCP sockets on the loopback interface: a server with a handler, clients, and closing.
(def server
  (net/server "127.0.0.1" "18629"
    (fn [conn]
      (defer (:close conn)
        (def msg (:read conn 1024))
        (:write conn (string "echo:" msg))))))
(pp (type server))
(def c (net/connect "127.0.0.1" "18629"))
(:write c "hello")
(pp (string (:read c 1024)))
(pp (:read c 1024))
(:close c)
(def c2 (net/connect "127.0.0.1" 18629))
(net/write c2 "two")
(pp (string (net/chunk c2 8)))
(net/close c2)
(pp (try (net/connect "127.0.0.1" "18630") ([e] :refused)))
(:close server)
(print "end of net")
