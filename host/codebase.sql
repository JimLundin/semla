CREATE TABLE graph (
    id TEXT PRIMARY KEY,
    format TEXT NOT NULL
) STRICT;

CREATE TABLE expression (
    id TEXT PRIMARY KEY,
    kind TEXT NOT NULL,
    value TEXT NOT NULL,
    CHECK (kind <> 'ref' OR value = '')
) STRICT;

CREATE TABLE operand (
    expression TEXT NOT NULL REFERENCES expression(id),
    slot INTEGER NOT NULL CHECK (slot >= 0),
    child TEXT NOT NULL REFERENCES expression(id),
    PRIMARY KEY (expression, slot)
) STRICT;

CREATE TABLE definition (
    id TEXT PRIMARY KEY,
    body TEXT NOT NULL REFERENCES expression(id)
) STRICT;

CREATE TABLE member (
    graph TEXT NOT NULL REFERENCES graph(id),
    slot INTEGER NOT NULL CHECK (slot >= 0),
    definition TEXT NOT NULL REFERENCES definition(id),
    position INTEGER NOT NULL CHECK (position >= 0),
    PRIMARY KEY (graph, slot),
    UNIQUE (graph, position)
) STRICT;

CREATE TABLE reference (
    graph TEXT NOT NULL,
    member INTEGER NOT NULL,
    ordinal INTEGER NOT NULL CHECK (ordinal >= 0),
    target INTEGER NOT NULL,
    PRIMARY KEY (graph, member, ordinal),
    FOREIGN KEY (graph, member) REFERENCES member(graph, slot),
    FOREIGN KEY (graph, target) REFERENCES member(graph, slot)
) STRICT;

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

CREATE TABLE checked_occurrence (
    graph TEXT NOT NULL,
    position INTEGER NOT NULL CHECK (position >= 0),
    member INTEGER NOT NULL,
    expression TEXT NOT NULL REFERENCES expression(id),
    PRIMARY KEY (graph, position),
    FOREIGN KEY (graph, member) REFERENCES member(graph, slot)
) STRICT;

CREATE TABLE checked_target (
    graph TEXT NOT NULL,
    target TEXT NOT NULL REFERENCES expression(id),
    position INTEGER NOT NULL,
    PRIMARY KEY (graph, target),
    UNIQUE (graph, position),
    FOREIGN KEY (graph, position) REFERENCES checked_occurrence(graph, position) ON DELETE CASCADE
) STRICT;

CREATE TABLE checked_call (
    graph TEXT NOT NULL REFERENCES graph(id),
    number INTEGER NOT NULL,
    root INTEGER NOT NULL CHECK (root IN (0, 1)),
    callee TEXT NOT NULL REFERENCES expression(id),
    signature TEXT NOT NULL REFERENCES expression(id),
    reused INTEGER NOT NULL CHECK (reused IN (0, 1)),
    PRIMARY KEY (graph, number)
) STRICT;

CREATE TABLE call_edge (
    graph TEXT NOT NULL,
    caller INTEGER NOT NULL,
    callee INTEGER NOT NULL,
    site INTEGER,
    ordinal INTEGER NOT NULL CHECK (ordinal >= 0),
    PRIMARY KEY (graph, caller, ordinal),
    FOREIGN KEY (graph, caller) REFERENCES checked_call(graph, number) ON DELETE CASCADE,
    FOREIGN KEY (graph, callee) REFERENCES checked_call(graph, number) ON DELETE CASCADE,
    FOREIGN KEY (graph, site) REFERENCES checked_occurrence(graph, position)
) STRICT;

CREATE TABLE checked_read (
    graph TEXT NOT NULL,
    caller INTEGER NOT NULL,
    ordinal INTEGER NOT NULL CHECK (ordinal >= 0),
    site INTEGER NOT NULL,
    kind TEXT NOT NULL CHECK (kind IN ('label', 'coverage')),
    subject TEXT NOT NULL REFERENCES expression(id),
    answer TEXT NOT NULL REFERENCES expression(id),
    PRIMARY KEY (graph, caller, ordinal),
    FOREIGN KEY (graph, caller) REFERENCES checked_call(graph, number) ON DELETE CASCADE,
    FOREIGN KEY (graph, site) REFERENCES checked_occurrence(graph, position)
) STRICT;

CREATE TABLE checked_query (
    graph TEXT NOT NULL,
    number INTEGER NOT NULL,
    context TEXT NOT NULL,
    inputs TEXT NOT NULL REFERENCES expression(id),
    proof TEXT NOT NULL,
    PRIMARY KEY (graph, number),
    FOREIGN KEY (graph, number) REFERENCES checked_call(graph, number) ON DELETE CASCADE
) STRICT;

CREATE INDEX queries_by_context ON checked_query(context, inputs);

CREATE TABLE query_type (
    graph TEXT NOT NULL,
    number INTEGER NOT NULL,
    member INTEGER NOT NULL,
    PRIMARY KEY (graph, number, member),
    FOREIGN KEY (graph, number) REFERENCES checked_query(graph, number) ON DELETE CASCADE,
    FOREIGN KEY (graph, member) REFERENCES member(graph, slot)
) STRICT;

PRAGMA application_id = 0x524F5354;
PRAGMA user_version = 4;
