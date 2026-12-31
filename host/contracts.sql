CREATE TABLE general_contract (
    graph TEXT NOT NULL,
    member INTEGER NOT NULL,
    contract TEXT NOT NULL REFERENCES expression(id),
    PRIMARY KEY (graph, member),
    FOREIGN KEY (graph, member) REFERENCES member(graph, slot)
) STRICT;

CREATE TABLE contract_dependency (
    graph TEXT NOT NULL,
    member INTEGER NOT NULL,
    callee INTEGER NOT NULL,
    PRIMARY KEY (graph, member, callee),
    FOREIGN KEY (graph, member) REFERENCES general_contract(graph, member) ON DELETE CASCADE,
    FOREIGN KEY (graph, callee) REFERENCES general_contract(graph, member) ON DELETE CASCADE
) STRICT;

CREATE TABLE contract_application (
    graph TEXT NOT NULL,
    number INTEGER NOT NULL,
    member INTEGER NOT NULL,
    application TEXT NOT NULL REFERENCES expression(id),
    PRIMARY KEY (graph, number),
    FOREIGN KEY (graph, number) REFERENCES checked_call(graph, number) ON DELETE CASCADE,
    FOREIGN KEY (graph, member) REFERENCES general_contract(graph, member) ON DELETE CASCADE
) STRICT;

PRAGMA user_version = 5;
