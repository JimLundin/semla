-- A graph is the ordered closure of one definition. Member 0 is
-- its root. Back edges refer to members, including during insertion.
CREATE TABLE graph (
    id TEXT PRIMARY KEY,
    format TEXT NOT NULL
) STRICT;

CREATE TABLE term (
    graph TEXT NOT NULL REFERENCES graph(id),
    position INTEGER NOT NULL,
    kind TEXT NOT NULL,
    value TEXT NOT NULL,
    target INTEGER,
    PRIMARY KEY (graph, position),
    FOREIGN KEY (graph, target) REFERENCES member(graph, slot)
        DEFERRABLE INITIALLY DEFERRED,
    CHECK ((kind = 'ref') = (target IS NOT NULL)),
    CHECK (target IS NULL OR value = '')
) STRICT;

CREATE TABLE member (
    graph TEXT NOT NULL,
    slot INTEGER NOT NULL,
    body INTEGER NOT NULL,
    PRIMARY KEY (graph, slot),
    FOREIGN KEY (graph, body) REFERENCES term(graph, position)
) STRICT;

CREATE TABLE child (
    graph TEXT NOT NULL,
    parent INTEGER NOT NULL,
    slot INTEGER NOT NULL,
    body INTEGER NOT NULL,
    PRIMARY KEY (graph, parent, slot),
    FOREIGN KEY (graph, parent) REFERENCES term(graph, position),
    FOREIGN KEY (graph, body) REFERENCES term(graph, position)
) STRICT;

-- Each revision has a complete namespace. An alias and a rename
-- change only these bindings and leave the graph untouched.
CREATE TABLE revision (
    id INTEGER PRIMARY KEY,
    parent INTEGER REFERENCES revision(id)
) STRICT;

CREATE TABLE binding (
    revision INTEGER NOT NULL REFERENCES revision(id),
    name TEXT NOT NULL,
    graph TEXT NOT NULL REFERENCES graph(id),
    PRIMARY KEY (revision, name)
) STRICT;

-- A replaceable view from the last successful build of this graph.
-- A term may have several checked calls for different inputs.
CREATE TABLE checked_call (
    graph TEXT NOT NULL REFERENCES graph(id),
    number INTEGER NOT NULL,
    root INTEGER NOT NULL CHECK (root IN (0, 1)),
    namespace TEXT NOT NULL,
    name TEXT NOT NULL,
    position INTEGER,
    inputs TEXT NOT NULL,
    result TEXT NOT NULL,
    failures TEXT NOT NULL,
    effects TEXT NOT NULL,
    PRIMARY KEY (graph, number),
    FOREIGN KEY (graph, position) REFERENCES term(graph, position)
) STRICT;

CREATE TABLE call_edge (
    graph TEXT NOT NULL,
    caller INTEGER NOT NULL,
    callee INTEGER NOT NULL,
    site INTEGER,
    FOREIGN KEY (graph, caller) REFERENCES checked_call(graph, number) ON DELETE CASCADE,
    FOREIGN KEY (graph, callee) REFERENCES checked_call(graph, number) ON DELETE CASCADE,
    FOREIGN KEY (graph, site) REFERENCES term(graph, position)
) STRICT;

PRAGMA application_id = 0x524F5354; -- ROST
PRAGMA user_version = 1;
