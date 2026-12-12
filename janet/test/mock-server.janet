# Run the mock provider as a process: janet test/mock-server.janet SCRIPT.jdn PORT-FILE
(import /test/mock)
(defn main [_ script port-file] (mock/serve-forever script port-file))
