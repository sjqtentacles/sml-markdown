structure Tests =
struct

  fun runAll () =
    let
      (* ---- Headings ---- *)
      val () = Harness.section "Headings"
      val () = Harness.checkString "h1"
                 ("<h1>Hello</h1>", Markdown.toHtml "# Hello")
      val () = Harness.checkString "h3"
                 ("<h3>Sub</h3>", Markdown.toHtml "### Sub")
      val () = Harness.checkString "h6"
                 ("<h6>Deep</h6>", Markdown.toHtml "###### Deep")
      val () = Harness.checkString "seven hashes is a paragraph"
                 ("<p>####### NotHeading</p>", Markdown.toHtml "####### NotHeading")

      (* ---- Paragraphs ---- *)
      val () = Harness.section "Paragraphs"
      val () = Harness.checkString "simple paragraph"
                 ("<p>Just text.</p>", Markdown.toHtml "Just text.")
      val () = Harness.checkString "multiple paragraphs"
                 ("<p>First.</p><p>Second.</p>",
                  Markdown.toHtml "First.\n\nSecond.")
      val () = Harness.checkString "soft wrap joins lines"
                 ("<p>one two</p>", Markdown.toHtml "one\ntwo")

      (* ---- Inline emphasis / strong / code ---- *)
      val () = Harness.section "Inline"
      val () = Harness.checkString "emphasis star"
                 ("<p><em>x</em></p>", Markdown.toHtml "*x*")
      val () = Harness.checkString "emphasis underscore"
                 ("<p><em>x</em></p>", Markdown.toHtml "_x_")
      val () = Harness.checkString "strong star"
                 ("<p><strong>x</strong></p>", Markdown.toHtml "**x**")
      val () = Harness.checkString "strong underscore"
                 ("<p><strong>x</strong></p>", Markdown.toHtml "__x__")
      val () = Harness.checkString "code span"
                 ("<p><code>x</code></p>", Markdown.toHtml "`x`")
      val () = Harness.checkString "mixed emphasis strong code"
                 ("<p>a <em>b</em> <strong>c</strong> <code>d</code></p>",
                  Markdown.toHtml "a *b* **c** `d`")
      val () = Harness.checkString "code span not parsed for emphasis"
                 ("<p><code>*x*</code></p>", Markdown.toHtml "`*x*`")

      (* ---- Links and images ---- *)
      val () = Harness.section "Links and images"
      val () = Harness.checkString "link"
                 ("<p><a href=\"http://e.com\">text</a></p>",
                  Markdown.toHtml "[text](http://e.com)")
      val () = Harness.checkString "image"
                 ("<p><img src=\"/a.png\" alt=\"alt\"></p>",
                  Markdown.toHtml "![alt](/a.png)")
      val () = Harness.checkString "autolink"
                 ("<p><a href=\"http://e.com\">http://e.com</a></p>",
                  Markdown.toHtml "<http://e.com>")

      (* ---- Code blocks ---- *)
      val () = Harness.section "Code blocks"
      val () = Harness.checkString "fenced code block"
                 ("<pre><code>let x = 1;\n</code></pre>",
                  Markdown.toHtml "```\nlet x = 1;\n```")
      val () = Harness.checkString "fenced code block with info"
                 ("<pre><code class=\"language-sml\">val x = 1\n</code></pre>",
                  Markdown.toHtml "```sml\nval x = 1\n```")
      val () = Harness.checkString "indented code block"
                 ("<pre><code>code here\n</code></pre>",
                  Markdown.toHtml "    code here")
      val () = Harness.checkString "code block escapes html"
                 ("<pre><code>&lt;tag&gt;\n</code></pre>",
                  Markdown.toHtml "```\n<tag>\n```")

      (* ---- Blockquotes ---- *)
      val () = Harness.section "Blockquotes"
      val () = Harness.checkString "blockquote"
                 ("<blockquote><p>quoted</p></blockquote>",
                  Markdown.toHtml "> quoted")
      val () = Harness.checkString "blockquote multiline"
                 ("<blockquote><p>line one line two</p></blockquote>",
                  Markdown.toHtml "> line one\n> line two")

      (* ---- Lists ---- *)
      val () = Harness.section "Lists"
      val () = Harness.checkString "unordered dash"
                 ("<ul><li>a</li><li>b</li></ul>",
                  Markdown.toHtml "- a\n- b")
      val () = Harness.checkString "unordered star"
                 ("<ul><li>a</li><li>b</li></ul>",
                  Markdown.toHtml "* a\n* b")
      val () = Harness.checkString "unordered plus"
                 ("<ul><li>a</li><li>b</li></ul>",
                  Markdown.toHtml "+ a\n+ b")
      val () = Harness.checkString "ordered list"
                 ("<ol><li>first</li><li>second</li></ol>",
                  Markdown.toHtml "1. first\n2. second")
      val () = Harness.checkString "list item with emphasis"
                 ("<ul><li><em>x</em></li></ul>",
                  Markdown.toHtml "- *x*")
      val () = Harness.checkString "nested unordered list"
                 ("<ul><li>a<ul><li>b</li></ul></li></ul>",
                  Markdown.toHtml "- a\n  - b")

      (* ---- Thematic breaks ---- *)
      val () = Harness.section "Thematic breaks"
      val () = Harness.checkString "thematic break dashes"
                 ("<hr>", Markdown.toHtml "---")
      val () = Harness.checkString "thematic break stars"
                 ("<hr>", Markdown.toHtml "***")
      val () = Harness.checkString "thematic break underscores"
                 ("<hr>", Markdown.toHtml "___")

      (* ---- Escaping ---- *)
      val () = Harness.section "Escaping"
      val () = Harness.checkString "html special chars escaped"
                 ("<p>a &lt; b &amp; c &gt; d</p>",
                  Markdown.toHtml "a < b & c > d")
      val () = Harness.checkString "backslash escape star"
                 ("<p>*not emphasis*</p>", Markdown.toHtml "\\*not emphasis\\*")
      val () = Harness.checkString "backslash escape backtick"
                 ("<p>`code`</p>", Markdown.toHtml "\\`code\\`")
      val () = Harness.checkString "hard line break"
                 ("<p>a<br>b</p>", Markdown.toHtml "a  \nb")

      (* ---- Edge cases ---- *)
      val () = Harness.section "Edge cases"
      val () = Harness.checkBool "empty input -> []"
                 (true, null (Markdown.parse ""))
      val () = Harness.checkString "empty input toHtml -> empty"
                 ("", Markdown.toHtml "")
      val () = Harness.checkString "whitespace only -> empty"
                 ("", Markdown.toHtml "   \n  \n")
      val () = Harness.checkString "combined document"
                 ("<h1>Title</h1><p>A <strong>bold</strong> para.</p><ul><li>x</li></ul>",
                  Markdown.toHtml "# Title\n\nA **bold** para.\n\n- x")

      (* ---- Emphasis flanking ---- *)
      val () = Harness.section "Emphasis flanking"
      val () = Harness.checkString "underscore inside a word"
                 ("<p>snake_case_name</p>",
                  Markdown.toHtml "snake_case_name")
      val () = Harness.checkString "strong underscore inside a word"
                 ("<p>a__b__c</p>",
                  Markdown.toHtml "a__b__c")
      val () = Harness.checkString "star inside a word"
                 ("<p>a<em>b</em>c</p>",
                  Markdown.toHtml "a*b*c")
      val () = Harness.checkString "spaced stars"
                 ("<p>2 * 3 * 4</p>",
                  Markdown.toHtml "2 * 3 * 4")
      val () = Harness.checkString "underscore after punctuation"
                 ("<p>-<em>(a)</em>-</p>",
                  Markdown.toHtml "-_(a)_-")
      val () = Harness.checkString "unclosed"
                 ("<p>*a **b</p>",
                  Markdown.toHtml "*a **b")

      (* ---- Nested emphasis ---- *)
      val () = Harness.section "Nested emphasis"
      val () = Harness.checkString "run of three"
                 ("<p><em><strong>x</strong></em></p>",
                  Markdown.toHtml "***x***")
      val () = Harness.checkString "strong inside em"
                 ("<p><em>a <strong>b</strong> c</em></p>",
                  Markdown.toHtml "*a **b** c*")
      val () = Harness.checkString "em inside strong"
                 ("<p><strong>a <em>b</em> c</strong></p>",
                  Markdown.toHtml "**a *b* c**")
      val () = Harness.checkString "em closes before strong"
                 ("<p><strong><em>a</em> b</strong></p>",
                  Markdown.toHtml "***a* b**")
      val () = Harness.checkString "multiple of three rule"
                 ("<p><em>foo<strong>bar</strong>baz</em></p>",
                  Markdown.toHtml "*foo**bar**baz*")
      val () = Harness.checkString "multiple of three rule, no match"
                 ("<p><em>foo**bar</em></p>",
                  Markdown.toHtml "*foo**bar*")
      val () = Harness.checkString "code span binds tighter"
                 ("<p><em>a <code>*</code> b</em></p>",
                  Markdown.toHtml "*a `*` b*")
      val () = Harness.checkString "link binds tighter"
                 ("<p>*<a href=\"u\">a*</a></p>",
                  Markdown.toHtml "*[a*](u)")
      val () = Harness.checkString "crossing runs"
                 ("<p><em>a _b</em> c_</p>",
                  Markdown.toHtml "*a _b* c_")

      (* ---- Unsafe URLs ---- *)
      val () = Harness.section "Unsafe URLs"
      val () = Harness.checkString "javascript autolink"
                 ("<p><a href=\"\">javascript:alert(1)</a></p>",
                  Markdown.toHtml "<javascript:alert(1)>")
      val () = Harness.checkString "mixed case link"
                 ("<p><a href=\"\">x</a></p>",
                  Markdown.toHtml "[x](JaVaScRiPt:a)")
      val () = Harness.checkString "tab inside the scheme"
                 ("<p><a href=\"\">x</a></p>",
                  Markdown.toHtml "[x](<java\tscript:a>)")
      val () = Harness.checkString "control before the scheme"
                 ("<p><a href=\"\">x</a></p>",
                  Markdown.toHtml "[x](<\001 javascript:a>)")
      val () = Harness.checkString "escaped colon"
                 ("<p><a href=\"\">x</a></p>",
                  Markdown.toHtml "[x](javascript\\:a)")
      val () = Harness.checkString "vbscript image"
                 ("<p><img src=\"\" alt=\"x\"></p>",
                  Markdown.toHtml "![x](vbscript:a)")
      val () = Harness.checkString "file link"
                 ("<p><a href=\"\">x</a></p>",
                  Markdown.toHtml "[x](file:///etc)")
      val () = Harness.checkString "data html"
                 ("<p><a href=\"\">data:text/html,x</a></p>",
                  Markdown.toHtml "<data:text/html,x>")
      val () = Harness.checkString "data png kept"
                 ("<p><img src=\"data:image/png;base64,AA\" alt=\"x\"></p>",
                  Markdown.toHtml "![x](data:image/png;base64,AA)")
      val () = Harness.checkString "scheme name in a path kept"
                 ("<p><a href=\"/javascript:a\">x</a></p>",
                  Markdown.toHtml "[x](/javascript:a)")

      (* ---- Link destinations and titles ---- *)
      val () = Harness.section "Link destinations and titles"
      val () = Harness.checkString "double-quoted title"
                 ("<p><a href=\"u\" title=\"title\">t</a></p>",
                  Markdown.toHtml "[t](u \"title\")")
      val () = Harness.checkString "single-quoted title on an image"
                 ("<p><img src=\"u\" alt=\"t\" title=\"a &quot;b&quot;\"></p>",
                  Markdown.toHtml "![t](u 'a \"b\"')")
      val () = Harness.checkString "parenthesised title"
                 ("<p><a href=\"u\" title=\"a\">t</a></p>",
                  Markdown.toHtml "[t](u (a))")
      val () = Harness.checkString "balanced parentheses"
                 ("<p><a href=\"http://e.com/a_(b)\">t</a></p>",
                  Markdown.toHtml "[t](http://e.com/a_(b))")
      val () = Harness.checkString "escaped parenthesis"
                 ("<p><a href=\"a)b\">t</a></p>",
                  Markdown.toHtml "[t](a\\)b)")
      val () = Harness.checkString "angle brackets"
                 ("<p><a href=\"a b\">t</a></p>",
                  Markdown.toHtml "[t](<a b>)")
      val () = Harness.checkString "surrounding space"
                 ("<p><a href=\"u\">t</a></p>",
                  Markdown.toHtml "[t](  u  )")
      val () = Harness.checkString "empty destination"
                 ("<p><a href=\"\">t</a></p>",
                  Markdown.toHtml "[t]()")
      val () = Harness.checkString "space in a bare destination"
                 ("<p>[t](a b)</p>",
                  Markdown.toHtml "[t](a b)")
      val () = Harness.checkString "unclosed destination"
                 ("<p>[t](a</p>",
                  Markdown.toHtml "[t](a")
      val () = Harness.checkString "title without a space before it"
                 ("<p>[t](&lt;u&gt;&quot;a&quot;)</p>",
                  Markdown.toHtml "[t](<u>\"a\")")

      (* ---- Link text ---- *)
      val () = Harness.section "Link text"
      val () = Harness.checkString "earlier bracket is not the opener"
                 ("<p>[1] see <a href=\"u\">docs</a></p>",
                  Markdown.toHtml "[1] see [docs](u)")
      val () = Harness.checkString "balanced brackets"
                 ("<p><a href=\"u\">a [b] c</a></p>",
                  Markdown.toHtml "[a [b] c](u)")
      val () = Harness.checkString "no link inside a link"
                 ("<p>[a <a href=\"u\">b</a> c](v)</p>",
                  Markdown.toHtml "[a [b](u) c](v)")
      val () = Harness.checkString "image inside a link"
                 ("<p><a href=\"v\"><img src=\"u\" alt=\"a\"></a></p>",
                  Markdown.toHtml "[![a](u)](v)")
      val () = Harness.checkString "escaped underscores"
                 ("<p><a href=\"u\">foo_bar_baz</a></p>",
                  Markdown.toHtml "[foo\\_bar\\_baz](u)")
      val () = Harness.checkString "escaped bracket"
                 ("<p><a href=\"u\">a]b</a></p>",
                  Markdown.toHtml "[a\\]b](u)")
      val () = Harness.checkString "image alt is plain text"
                 ("<p><img src=\"u\" alt=\"a b _c_\"></p>",
                  Markdown.toHtml "![a *b* \\_c\\_](u)")
      val () = Harness.checkString "bracket inside a code span"
                 ("<p>[a <code>](u)</code> b</p>",
                  Markdown.toHtml "[a `](u)` b")

      (* ---- Inline across lines ---- *)
      val () = Harness.section "Inline across lines"
      val () = Harness.checkString "emphasis"
                 ("<p>a <em>b c</em> d</p>",
                  Markdown.toHtml "a *b\nc* d")
      val () = Harness.checkString "link text"
                 ("<p><a href=\"u\">a b</a></p>",
                  Markdown.toHtml "[a\nb](u)")
      val () = Harness.checkString "code span"
                 ("<p><code>a b</code></p>",
                  Markdown.toHtml "`a\nb`")
      val () = Harness.checkString "hard break inside emphasis"
                 ("<p><em>a<br>b</em></p>",
                  Markdown.toHtml "*a  \nb*")
      val () = Harness.checkString "backslash hard break"
                 ("<p>a<br>b</p>",
                  Markdown.toHtml "a\\\nb")
      val () = Harness.checkString "one trailing space is soft"
                 ("<p>a b</p>",
                  Markdown.toHtml "a \n b")
      val () = Harness.checkString "no hard break at the end"
                 ("<p>a</p>",
                  Markdown.toHtml "a  ")
      val () = Harness.checkString "no autolink across lines"
                 ("<p>&lt;http://a b&gt;</p>",
                  Markdown.toHtml "<http://a\nb>")

      (* ---- Indentation ---- *)
      val () = Harness.section "Indentation"
      val () = Harness.checkString "comment in indented code"
                 ("<pre><code># install\nmake\n</code></pre>",
                  Markdown.toHtml "    # install\n    make")
      val () = Harness.checkString "markers in indented code"
                 ("<pre><code>- a\n&gt; b\n---\n</code></pre>",
                  Markdown.toHtml "    - a\n    > b\n    ---")
      val () = Harness.checkString "three spaces still start a block"
                 ("<h1>a</h1>",
                  Markdown.toHtml "   # a")
      val () = Harness.checkString "indented line continues a paragraph"
                 ("<p>a # b</p>",
                  Markdown.toHtml "a\n    # b")
      val () = Harness.checkString "blank line inside"
                 ("<pre><code>a\n\nb\n</code></pre>",
                  Markdown.toHtml "    a\n\n    b")
      val () = Harness.checkString "extra spaces on a blank line kept"
                 ("<pre><code>a\n  \nb\n</code></pre>",
                  Markdown.toHtml "    a\n      \n    b")
      val () = Harness.checkString "trailing blank lines dropped"
                 ("<pre><code>a\n</code></pre><p>b</p>",
                  Markdown.toHtml "    a\n\n\nb")
      val () = Harness.checkString "tab"
                 ("<pre><code>foo\n</code></pre>",
                  Markdown.toHtml "\tfoo")
      val () = Harness.checkString "spaces then tab"
                 ("<pre><code>foo\tbar\n</code></pre>",
                  Markdown.toHtml "  \tfoo\tbar")
      val () = Harness.checkString "tab wider than needed after a quote marker"
                 ("<blockquote><pre><code>  foo\n</code></pre></blockquote>",
                  Markdown.toHtml ">\t\tfoo")
      val () = Harness.checkString "tab after a bullet"
                 ("<ul><li><p>a</p><p>b</p></li></ul>",
                  Markdown.toHtml "-\ta\n\n\tb")

      (* ---- Fences ---- *)
      val () = Harness.section "Fences"
      val () = Harness.checkString "three backticks used as a code span"
                 ("<p><code>js</code> is inline more</p>",
                  Markdown.toHtml "```js``` is inline\nmore")
      val () = Harness.checkString "shorter fence inside"
                 ("<pre><code>```\nx\n```\n</code></pre>",
                  Markdown.toHtml "````\n```\nx\n```\n````")
      val () = Harness.checkString "longer closing fence"
                 ("<pre><code>x\n</code></pre><p>y</p>",
                  Markdown.toHtml "```\nx\n````\ny")
      val () = Harness.checkString "closing fence takes no info"
                 ("<pre><code>x\n``` y\n</code></pre>",
                  Markdown.toHtml "```\nx\n``` y\n```")
      val () = Harness.checkString "tilde fence"
                 ("<pre><code class=\"language-sml\">a\n```\n</code></pre>",
                  Markdown.toHtml "~~~ sml\na\n```\n~~~")
      val () = Harness.checkString "two tildes are text"
                 ("<p>~~ a</p>",
                  Markdown.toHtml "~~\na")
      val () = Harness.checkString "first word of the info string"
                 ("<pre><code class=\"language-sml\">a\n</code></pre>",
                  Markdown.toHtml "```sml numbered x\na\n```")
      val () = Harness.checkString "indent of the fence removed"
                 ("<pre><code> a\nb\n</code></pre>",
                  Markdown.toHtml "  ```\n   a\n b\n  ```")
      val () = Harness.checkString "unclosed fence"
                 ("<pre><code>x\n</code></pre>",
                  Markdown.toHtml "```\nx\n")

      (* ---- List items ---- *)
      val () = Harness.section "List items"
      val () = Harness.checkString "loose ordered list"
                 ("<ol><li><p>a</p></li><li><p>b</p></li></ol>",
                  Markdown.toHtml "1. a\n\n2. b")
      val () = Harness.checkString "continuation line"
                 ("<ul><li>a more</li></ul>",
                  Markdown.toHtml "- a\n  more")
      val () = Harness.checkString "lazy continuation line"
                 ("<ul><li>a more</li></ul>",
                  Markdown.toHtml "- a\nmore")
      val () = Harness.checkString "indented siblings"
                 ("<ul><li>a</li><li>b</li></ul>",
                  Markdown.toHtml "  - a\n  - b")
      val () = Harness.checkString "three levels and back"
                 ("<ul><li>a<ul><li>b<ul><li>c</li></ul></li></ul></li><li>d</li></ul>",
                  Markdown.toHtml "- a\n  - b\n    - c\n- d")
      val () = Harness.checkString "one space does not nest"
                 ("<ul><li>a</li><li>b</li></ul>",
                  Markdown.toHtml "- a\n - b")
      val () = Harness.checkString "nesting under an ordered item needs its width"
                 ("<ol><li>a</li></ol><ul><li>b</li></ul>",
                  Markdown.toHtml "1. a\n  - b\n")
      val () = Harness.checkString "nested in an ordered item"
                 ("<ol><li>a<ul><li>b</li></ul></li></ol>",
                  Markdown.toHtml "1. a\n   - b")
      val () = Harness.checkString "two paragraphs"
                 ("<ul><li><p>a</p><p>b</p></li><li><p>c</p></li></ul>",
                  Markdown.toHtml "- a\n\n  b\n- c")
      val () = Harness.checkString "only the inner list is loose"
                 ("<ul><li>a<ul><li><p>b</p><p>c</p></li></ul></li><li>d</li></ul>",
                  Markdown.toHtml "- a\n  - b\n\n    c\n- d")
      val () = Harness.checkString "fence in an item"
                 ("<ul><li><pre><code>x\n\ny\n</code></pre></li><li>b</li></ul>",
                  Markdown.toHtml "- ```\n  x\n\n  y\n  ```\n- b")
      val () = Harness.checkString "indented code in an item"
                 ("<ul><li><pre><code>a\n</code></pre></li></ul>",
                  Markdown.toHtml "-     a")
      val () = Harness.checkString "empty items"
                 ("<ul><li></li><li>a</li><li></li></ul>",
                  Markdown.toHtml "-\n- a\n-")
      val () = Harness.checkString "one blank line at most at the start"
                 ("<ul><li></li></ul><p>a</p>",
                  Markdown.toHtml "-\n\n  a")
      val () = Harness.checkString "start number"
                 ("<ol start=\"3\"><li>a</li><li>b</li></ol>",
                  Markdown.toHtml "3. a\n7. b")
      val () = Harness.checkString "start number zero"
                 ("<ol start=\"0\"><li>a</li></ol>",
                  Markdown.toHtml "0) a")
      val () = Harness.checkString "nine digits"
                 ("<ol start=\"999999999\"><li>a</li></ol>",
                  Markdown.toHtml "999999999. a")
      val () = Harness.checkString "ten digits"
                 ("<p>1234567890. a</p>",
                  Markdown.toHtml "1234567890. a")
      val () = Harness.checkString "another bullet starts a new list"
                 ("<ul><li>a</li></ul><ul><li>b</li></ul>",
                  Markdown.toHtml "- a\n+ b")
      val () = Harness.checkString "another delimiter starts a new list"
                 ("<ol><li>a</li></ol><ol start=\"2\"><li>b</li></ol>",
                  Markdown.toHtml "1. a\n2) b")
      val () = Harness.checkString "text after a loose list"
                 ("<ul><li>a</li></ul><p>b</p>",
                  Markdown.toHtml "- a\n\nb")

      (* ---- Lists and paragraphs ---- *)
      val () = Harness.section "Lists and paragraphs"
      val () = Harness.checkString "number other than 1"
                 ("<p>in 1986. A year</p>",
                  Markdown.toHtml "in\n1986. A year")
      val () = Harness.checkString "number 1"
                 ("<p>in</p><ol><li>a</li></ol>",
                  Markdown.toHtml "in\n1. a")
      val () = Harness.checkString "bullet"
                 ("<p>in</p><ul><li>a</li></ul>",
                  Markdown.toHtml "in\n- a")
      val () = Harness.checkString "empty item"
                 ("<p>in - 1. b</p>",
                  Markdown.toHtml "in\n-\n1.\nb")

      (* ---- Spaced thematic breaks ---- *)
      val () = Harness.section "Spaced thematic breaks"
      val () = Harness.checkString "stars"
                 ("<hr>",
                  Markdown.toHtml "* * *")
      val () = Harness.checkString "dashes"
                 ("<hr>",
                  Markdown.toHtml "- - -")
      val () = Harness.checkString "underscores and tabs"
                 ("<hr>",
                  Markdown.toHtml " _\t_ _ ")
      val () = Harness.checkString "two markers"
                 ("<ul><li><ul><li></li></ul></li></ul>",
                  Markdown.toHtml "- -")
      val () = Harness.checkString "other text"
                 ("<ul><li><ul><li>a</li></ul></li></ul>",
                  Markdown.toHtml "* * a")
      val () = Harness.checkString "between items"
                 ("<ul><li>a</li></ul><hr><ul><li>b</li></ul>",
                  Markdown.toHtml "* a\n* * *\n* b")

      (* ---- Blockquote continuation ---- *)
      val () = Harness.section "Blockquote continuation"
      val () = Harness.checkString "heading ends it"
                 ("<blockquote><p>a</p></blockquote><h1>h</h1>",
                  Markdown.toHtml "> a\n# h")
      val () = Harness.checkString "list ends it"
                 ("<blockquote><p>a</p></blockquote><ul><li>b</li></ul>",
                  Markdown.toHtml "> a\n- b")
      val () = Harness.checkString "fence ends it"
                 ("<blockquote><p>a</p></blockquote><pre><code>b\n</code></pre>",
                  Markdown.toHtml "> a\n```\nb\n```")
      val () = Harness.checkString "text continues a paragraph"
                 ("<blockquote><p>a b</p></blockquote>",
                  Markdown.toHtml "> a\nb")
      val () = Harness.checkString "text does not continue a heading"
                 ("<blockquote><h1>a</h1></blockquote><p>b</p>",
                  Markdown.toHtml "> # a\nb")
      val () = Harness.checkString "text continues a nested paragraph"
                 ("<blockquote><ul><li>a b</li></ul></blockquote>",
                  Markdown.toHtml "> - a\nb")
      val () = Harness.checkString "quote inside a quote"
                 ("<blockquote><p>a</p><blockquote><p>b</p></blockquote><p>c</p></blockquote>",
                  Markdown.toHtml "> a\n> > b\n>\n> c")

      (* ---- Line endings ---- *)
      val () = Harness.section "Line endings"
      val () = Harness.checkString "CRLF hard break"
                 ("<p>a<br>b</p>",
                  Markdown.toHtml "a  \013\nb")
      val () = Harness.checkString "CRLF fence"
                 ("<pre><code>x\n</code></pre>",
                  Markdown.toHtml "```\013\nx\013\n```\013\n")
      val () = Harness.checkString "lone CR"
                 ("<h1>a</h1><p>b</p>",
                  Markdown.toHtml "# a\013b")
      val () = Harness.checkString "CRLF blank line"
                 ("<p>a</p><p>b</p>",
                  Markdown.toHtml "a\013\n\013\nb")
      val () = Harness.checkString "NUL"
                 ("<p>a\239\191\189b</p>",
                  Markdown.toHtml "a\000b")

      (* ---- Node tree ---- *)
      val () = Harness.section "Node tree"
      val () = Harness.checkBool "hard break is an element, text is joined"
                 (true, Markdown.parse "a\\_b\nc  \nd"
                        = [Html.el "p" [] [Html.text "a_b c", Html.void "br" [],
                                           Html.text "d"]])
      val () = Harness.checkString "10,000 nested quotes"
                 ("<p>a</p>",
                  let val html = Markdown.toHtml
                                   (CharVector.tabulate (10000, fn _ => #">") ^ "a")
                  in String.substring (html, 120000, 8) end)

      (* ---- Unsafe URLs in disguise ---- *)
      val () = Harness.section "Unsafe URLs in disguise"
      val () = Harness.checkString "tabs, controls and case"
                 ("<p><a href=\"\">x</a></p>",
                  Markdown.toHtml "[x](<\001 JaVa\tScript:a>)")
      val () = Harness.checkString "backslash escape"
                 ("<p><a href=\"\">x</a></p>",
                  Markdown.toHtml "[x](javascript\\:a)")
      val () = Harness.checkString "an entity is not decoded"
                 ("<p><a href=\"&amp;#106;avascript:a\">x</a></p>",
                  Markdown.toHtml "[x](&#106;avascript:a)")
      val () = Harness.checkString "XML type that starts like an image type"
                 ("<p><a href=\"\">x</a></p>",
                  Markdown.toHtml "[x](data:image/gif+xml,a)")
      val () = Harness.checkString "image type without parameters"
                 ("<p><img src=\"data:image/gif,a\" alt=\"x\"></p>",
                  Markdown.toHtml "![x](data:image/gif,a)")

      (* ---- Hostile input ----
         Each of these takes well under a second in linear time, and minutes in
         quadratic time. *)
      val () = Harness.section "Hostile input"
      fun rep (k, s) = String.concat (List.tabulate (k, fn _ => s))
      val big = 100000
      fun sizeOf s = size (Markdown.toHtml s)
      val () = Harness.checkInt "runs that never match"
                 (7 + 6 * big - 1, sizeOf (rep (big, "_a ") ^ rep (big, "a* ")))
      val () = Harness.checkInt "nested brackets"
                 (7 + 2 * big + 1, sizeOf (rep (big, "[") ^ "a" ^ rep (big, "]")))
      val () = Harness.checkInt "links after open brackets"
                 (7 + 18 * big, sizeOf (rep (big, "[") ^ rep (big, "[a](b)")))
      val () = Harness.checkInt "links that never end"
                 (7 + 5 * big, sizeOf (rep (big, "[a](b")))
      val () = Harness.checkInt "quotes, then lazy lines"
                 (8 + 25 * big + 2 * big,
                  sizeOf (rep (big, ">") ^ "a" ^ rep (big, "\na")))
      val () = Harness.checkInt "nested lists on one line"
                 (18 * big + 1, sizeOf (rep (big, "- ") ^ "a"))
      val () = Harness.checkInt "nested lists, then blank lines"
                 (18 * big + 1, sizeOf (rep (big, "- ") ^ "a" ^ rep (big, "\n")))
      val () = Harness.checkString "32 nested parentheses in a destination"
                 ("<p><a href=\"" ^ rep (32, "(") ^ rep (32, ")") ^ "\">a</a></p>",
                  Markdown.toHtml ("[a](" ^ rep (32, "(") ^ rep (32, ")") ^ ")"))
      val () = Harness.checkString "breaks and lists on one line"
                 ("<ul><li><ul><li><hr></li></ul></li></ul>",
                  Markdown.toHtml "- + * * *")
      val () = Harness.checkString "marker of another kind, then a break"
                 ("<ul><li><hr></li></ul>",
                  Markdown.toHtml "* - - -")
    in
      ()
    end

  fun run () = (Harness.reset (); runAll (); Harness.run ())
end
