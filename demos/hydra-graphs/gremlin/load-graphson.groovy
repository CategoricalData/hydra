// Gremlin Server startup script: load the GraphSON file(s) named by HYDRA_GRAPHSON (comma-separated) into the graph.
def globals = [:]
globals << [hook : [
  onStartUp: { ctx ->
    def files = (System.getenv("HYDRA_GRAPHSON") ?: "").split(",").findAll { it }
    files.each { f ->
      ctx.logger.info("hydra-graphs: loading " + f)
      graph.io(IoCore.graphson()).readGraph(f)
    }
    ctx.logger.info("hydra-graphs: loaded " + graph.traversal().V().count().next() + " vertices, "
      + graph.traversal().E().count().next() + " edges")
  }
] as LifeCycleHook]
globals << [g : traversal().withEmbedded(graph)]
