from typing import Literal
import re
import networkx as nx
import matplotlib.pyplot as plt

type Rel = tuple[Literal["at"], int, int] | tuple[Literal["from"], str, int, int] | tuple[Literal["between"], str, str] |  None

def parse_line(s: str) -> tuple[str, Rel]:
    # A is at 10606,13707
    m = re.search(r"([A-Z]+) is at (\d+),(\d+)", s)
    if m: return m.group(1), ("at", int(m.group(2)), int(m.group(3)))
    # B is +17,-161 from A
    m = re.search(r"([A-Z]+) is ([+-]?\d+),([+-]?\d+) from ([A-Z]+)", s)
    if m: return m.group(1), ("from", m.group(4), int(m.group(2)), int(m.group(3)))
    # D is between E and B
    m = re.search(r"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)", s)
    if m: return m.group(1), ("between", m.group(2), m.group(3))
    # invalid
    return "", None


def parse(exn: int = 0) -> dict[str, Rel]:
    path = "../inputs/7.txt" if exn == 0 else f"../inputs/7ex{exn}.txt"
    with open(path) as f:
        lines =  f.read().strip().split('\n')
        return dict(map(parse_line, lines))


# def get_edges(s: str, rel: Rel) -> list[tuple[str,str]]:
#     match rel:
#         case "from", a, _, _: return [(a,s)]
#         case "between", a, b: return [a,b]
#         case "at", _, _ : return []
#         case None: return []

G = nx.Graph()
rels = parse()
for s, rel in rels.items():
    match rel:
        case "from", a, _, _:
            G.add_node(s)
            G.add_node(a)
            G.add_edge(s, a)
        case "between", a, b: 
            G.add_node(s)
            G.add_node(a)
            G.add_node(b)
            G.add_node(f"{s}_{a}_{b}", color="red", size=50)
            G.add_edge(s, f"{s}_{a}_{b}")
            G.add_edge(a, f"{s}_{a}_{b}")
            G.add_edge(b, f"{s}_{a}_{b}")
        case "at", _, _ : 
            G.add_node(s, color="yellow")

# nx.draw(
#     G,
#     with_labels=True,
#     labels={
#         n: n for n, d in G.nodes(data=True)
#         if d.get("color") != "red"
#     },
#     node_color=[d.get("color", "skyblue") for _, d in G.nodes(data=True)],
#     node_size=[d.get("size", 300) for _, d in G.nodes(data=True)],
# )
plt.figure(figsize=(14, 10))

nx.draw(
    G,
    pos=nx.kamada_kawai_layout(G),
    with_labels=True,
    labels={
        n: n for n, d in G.nodes(data=True)
        if d.get("color") != "red"
    },
    node_color=[d.get("color", "skyblue") for _, d in G.nodes(data=True)],
    node_size=[d.get("size", 300) for _, d in G.nodes(data=True)],
    font_size=9,
    width=0.8,
    edge_color="gray",
)

plt.tight_layout()
plt.show()
# plt.show()
