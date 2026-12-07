---
name: plantuml-to-mermaid
description: Convert a PlantUML source block in an org-mode file into an equivalent Mermaid source block, inserted directly below the original. MUST USE when asked to convert a PlantUML diagram to Mermaid in an org file.
---

# Skill: PlantUML to Mermaid

Converts a PlantUML diagram (typically inside a `#+begin_src plantuml ... #+end_src` block in an org-mode file) into an equivalent Mermaid diagram, and inserts the new Mermaid block immediately below the original. The original PlantUML block is left untouched.

## Detection

Apply when the user asks to "convert this plantuml to mermaid", "make a mermaid version of this diagram", or similar. The target is usually the highlighted/selected region in the editor, or the PlantUML block referenced in the conversation.

## Steps

### 1. Locate the PlantUML block

- If the user has selected lines, those are the source.
- Otherwise, find the `#+begin_src plantuml ... #+end_src` block in the open org file.
- Read the surrounding file (with the `Read` tool) to know exactly where to insert the new block.

### 2. Translate PlantUML to Mermaid

Map PlantUML constructs to their Mermaid equivalents:

| PlantUML | Mermaid (`flowchart TD`) |
|---|---|
| `actor "User" as user` | `user(["User"])` |
| `file "X" as f` / `node "X" as n` / `rectangle "X" as r` | `n["X"]` |
| `collections "X" as c` | `c["X"]` |
| `database "X" as d` | `d[("X")]` |
| `package "Name" as p { ... }` | `subgraph p["Name"] ... end` |
| `a --> b` | `a --> b` |
| `a -> b` | `a --> b` |
| `a --> b : Label` | `a -->|Label| b` |
| `\n` in label | `<br/>` |

Notes:
- Default to `flowchart TD` for component/container diagrams. Use `sequenceDiagram` if the source is clearly a sequence diagram.
- Preserve every node id, label, and edge label exactly.
- Preserve grouping (`package`/`rectangle` containers become `subgraph`).
- Quote subgraph titles when they contain spaces: `subgraph foo["My Name"]`.

### 3. Insert the new source block

Insert immediately after the closing `#+end_src` of the original PlantUML block, separated by a blank line. Use this header, matching the basename of the original `:file` argument but with a `.png` extension:

```
#+begin_src mermaid :file <same-basename>.png :exports none
flowchart TD
    ...
#+end_src
```

If the original PlantUML block used `:exports none`, mirror that on the Mermaid block. Otherwise omit `:exports`.

### 4. Verify

- Do not modify the original PlantUML block.
- Confirm every node, subgraph, and edge from the source appears in the Mermaid output.
- Confirm edge labels (e.g. `HTTP`, `A2A`, `MCP`) are preserved as `|Label|`.

## Example

Input (org block):

```
#+begin_src plantuml :file arch.svg :exports none
actor "User" as user
package "Kubernetes" as k8s {
  node "api" as api
}
user --> api : HTTP
#+end_src
```

Output (inserted below, original block left intact):

```
#+begin_src mermaid :file arch.png :exports none
flowchart TD
    user(["User"])

    subgraph k8s["Kubernetes"]
        api["api"]
    end

    user -->|HTTP| api
#+end_src
```
