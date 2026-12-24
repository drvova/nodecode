package slack

import "core:testing"

@(test)
test_as_text :: proc(t: ^testing.T) {
	Case :: struct {
		marked, text: string,
		addressed:    bool,
	}
	for c in ([]Case {
			{"<@U0> hi there", "hi there", true},
			{"hi <@U0> there", "hi @U0 there", true},
			{"<@U1> hi", "@U1 hi", false},
			{"see <https://a.b/c|the page> in <#C1|general>", "see the page (https://a.b/c) in #general", false},
			{"<https://a.b|a.b> <!here>", "https://a.b @here", false},
			{"a &lt;b&gt; &amp;&amp; &amp;lt; c", "a <b> && &lt; c", false},
			{"1 < 2", "1 < 2", false},
		}) {
		text, addressed := as_text(c.marked, "U0")
		testing.expect_value(t, text, c.text)
		testing.expect_value(t, addressed, c.addressed)
	}
}
