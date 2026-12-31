-- The library ABI names are part of the compiler interface. A stored
-- program pins each name to an immutable module graph.
CREATE TABLE IF NOT EXISTS graph_library (
    graph TEXT NOT NULL REFERENCES graph(id),
    module TEXT NOT NULL,
    target TEXT NOT NULL REFERENCES graph(id),
    PRIMARY KEY (graph, module)
) STRICT;
