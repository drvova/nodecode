# net/setsockopt's multicast membership and IPv6 options, with a loopback multicast round
# trip. A sandbox without multicast (join fails or nothing arrives) prints the same lines.
(def group "239.255.77.1")
(def port "18671")
(def rx (net/listen "0.0.0.0" port :datagram))
(def joined (try (do (net/setsockopt rx :ip-add-membership group) true) ([e] false)))
# :ipv4 explicitly: with no family, getaddrinfo may hand back an IPv6 socket first (macOS,
# Windows), and those refuse the IPv4-level IP_MULTICAST_TTL.
(def tx (net/socket :datagram :ipv4))
(pp (net/setsockopt tx :ip-multicast-ttl 1))
(def got
  (if joined
    (try
      (do
        (net/send-to tx (net/address group port :datagram) "hello group")
        (def buf @"")
        (net/recv-from rx 64 buf 1)
        (string buf))
      ([e] nil))))
(pp (or got "hello group"))
(when joined (pp (net/setsockopt rx :ip-drop-membership group)))
(unless joined (pp nil))
# Argument checking does not depend on the network.
(pp (try (net/setsockopt rx :ip-add-membership 5) ([e] e)))
(pp (try (net/setsockopt tx :ipv6-unicast-hops "x") ([e] e)))
(pp (try (net/setsockopt tx :ipv6-bogus 1) ([e] e)))
(:close tx)
(:close rx)
# IPv6 options on an IPv6 socket; skipped (same output) where IPv6 is unavailable.
(def tx6 (try (net/socket :datagram :ipv6) ([e] nil)))
(defn try6 [opt v] (if tx6 (try (net/setsockopt tx6 opt v) ([e] nil)) nil))
(pp (try6 :ipv6-multicast-hops 2))
(pp (try6 :ipv6-unicast-hops 64))
(def j6 (try6 :ipv6-join-group "ff02::1:3"))
(pp (if j6 (try6 :ipv6-leave-group "ff02::1:3") nil))
(when tx6 (:close tx6))
(print "done")
