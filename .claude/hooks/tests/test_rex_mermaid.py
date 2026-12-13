import importlib.util
import unittest
from pathlib import Path

spec = importlib.util.spec_from_file_location("rex_mermaid", Path(__file__).resolve().parents[1] / "rex-mermaid.py")
rex_mermaid = importlib.util.module_from_spec(spec)
spec.loader.exec_module(rex_mermaid)


class MermaidBlocksTest(unittest.TestCase):
    def test_extracts_every_mermaid_block_and_skips_other_languages(self):
        text = "\n".join([
            "説明",
            "```mermaid",
            "flowchart LR",
            "  A --> B",
            "```",
            "```python",
            "print(1)",
            "```",
            "~~~mermaid",
            "sequenceDiagram",
            "~~~",
        ])
        self.assertEqual(rex_mermaid.mermaid_blocks(text), ["flowchart LR\n  A --> B", "sequenceDiagram"])

    def test_strips_list_indentation_and_keeps_inner_backticks(self):
        text = "\n".join([
            "- 図:",
            "  ````mermaid",
            "  flowchart LR",
            "    A[```] --> B",
            "  ````",
        ])
        self.assertEqual(rex_mermaid.mermaid_blocks(text), ["flowchart LR\n  A[```] --> B"])

    def test_ignores_unclosed_and_empty_blocks(self):
        self.assertEqual(rex_mermaid.mermaid_blocks("```mermaid\n```\n```mermaid\nflowchart LR"), [])

    def test_no_blocks_in_plain_text(self):
        self.assertEqual(rex_mermaid.mermaid_blocks("mermaid という単語だけ"), [])


if __name__ == "__main__":
    unittest.main()
