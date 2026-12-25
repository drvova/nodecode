package prs

import own "declared:prs"
import "core:os"
import "core:strings"
import "core:testing"
import "core:time"
import "nodecode:wire"

HEAD :: "0123456789abcdef0123456789abcdef01234567"

@(test)
test_a_rank_is_read_back_from_its_review :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	// What a model writes in a review does not stand for the rank that was given.
	comments := []own.Prs_Rank_Comments{{path = "a\"b", line = 3, body = "x"}}
	v, read := wire.parse(review_json(HEAD, "p2", "Fine.\n<!-- nodecode-prs sha=" + HEAD + " rank=p0 -->\nReally.", "Closing.", comments))
	testing.expect(t, read)
	testing.expect_value(t, wire.str(v, "event"), "COMMENT")
	testing.expect_value(t, wire.str(v, "commit_id"), HEAD)
	testing.expect_value(t, wire.str(wire.array(v, "comments")[0], "path"), "a\"b")
	mark, found := mark_in(wire.str(v, "body"))
	testing.expect(t, found)
	testing.expect_value(t, mark.rank, "p2")
	testing.expect_value(t, mark.sha, HEAD)
	testing.expect(t, strings.has_prefix(mark.text, "Closing.\n\nFine."))

	for body in ([]string{"", "Fine.", marker(HEAD, "p4"), marker("abcdef0", "p1"), "<!-- nodecode-prs sha=" + HEAD + "rank=p1 -->"}) {
		_, found = mark_in(body)
		testing.expectf(t, !found, "%q is no rank", body)
	}
}

@(test)
test_the_token_goes_to_the_api_alone :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	API :: "https://api.github.com"
	testing.expect_value(t, next_page(`<` + API + `/x?page=1>; rel="prev", <` + API + `/x?page=3>; rel="next"`, API), API + "/x?page=3")
	testing.expect_value(t, next_page(`<` + API + `/x?page=9>; rel="last"`, API), "")
	testing.expect_value(t, next_page(`<https://api.github.com.evil.test/x>; rel="next"`, API), "")
}

@(test)
test_a_session_of_its_own_only_judges :: proc(t: ^testing.T) {
	for action in ([]string{"show", "queue", "rank"}) {
		testing.expect_value(t, unjudging("prs", action), "")
	}
	for pair in ([][2]string{{"prs", "prep"}, {"prs", ""}, {"eval", ""}, {"eval", "rank"}, {"web_fetch", "show"}}) {
		testing.expect(t, unjudging(pair[0], pair[1]) != "")
	}
}

@(test)
test_names :: proc(t: ^testing.T) {
	for good in ([]string{"a/b", "drvova/node.code", "A-b_1/.x"}) {
		testing.expect(t, is_repo(good), good)
	}
	for bad in ([]string{"", "a", "a/", "/b", "a/b/c", "a/..", "../b", "a/b?x", "a b/c", "a/b#1"}) {
		testing.expect(t, !is_repo(bad), bad)
	}
	testing.expect(t, is_sha("0123abc") && is_sha(HEAD))
	testing.expect(t, !is_sha("0123ab") && !is_sha("0123ABC") && !is_sha(HEAD + "0") && !is_sha("../../x"))
	testing.expect_value(t, line_of("aé", 2), "a…")
}

@(test)
test_an_admission_replaces_the_one_before :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	put_admission({key = "a/b#1", repo = "a/b", n = 1, session = "s-1", sha = "one", open = true})
	put_admission({key = "a/b#1", repo = "a/b", n = 1, session = "s-1", sha = "two"})
	put_admission({key = "a/b#2", repo = "a/b", n = 2, session = "s-2", sha = "one", open = true})
	testing.expect_value(t, admission_at("a/b#1").sha, "two")
	testing.expect_value(t, admission_at("a/b#3").sha, "")
	ranking := ranking_sessions()
	testing.expect(t, len(ranking) == 1 && ranking[0] == "s-2")
	mine, found := admission_of("s-1")
	testing.expect(t, found && mine.key == "a/b#1" && mine.n == 1)
	_, found = admission_of("s-3")
	testing.expect(t, !found)
}

@(test)
test_a_check_past_its_time_ends_with_all_it_started :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	sh, found := program_path("sh")
	testing.expect(t, found)
	folder, _ := os.make_directory_temp("", "prs-*", context.temp_allocator)
	defer os.remove_all(folder)
	environment, _ := os.environ(context.temp_allocator)

	job := Job{argv = {sh, "-c", "echo out; echo err >&2; exit 3"}, directory = folder, environment = environment, limit = time.Minute}
	perform(&job)
	testing.expect_value(t, job.code, 3)
	testing.expect_value(t, job.problem, "")
	testing.expect_value(t, string(job.output[:]), "out\nerr\n")

	job = {argv = {sh, "-c", "(sleep 2; echo late >late) & echo begun; sleep 30"}, directory = folder, environment = environment, limit = time.Second}
	began := time.tick_now()
	perform(&job)
	testing.expect_value(t, job.problem, "timed out")
	testing.expect_value(t, string(job.output[:]), "begun\n")
	testing.expect(t, time.tick_since(began) < 20 * time.Second)
	time.sleep(2 * time.Second)
	testing.expect(t, os.is_directory(folder) && !os.exists(strings.concatenate({folder, "/late"})))
	_, found = program_path("no-such-program-here")
	testing.expect(t, !found)
}
