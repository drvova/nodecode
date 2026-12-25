package team

import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"

// The folder a team shares. Its files are all that the sessions have in common.

VERIFY :: #load("verify.sh", string)
LOG :: #load("log.sh", string)

PRIVATE :: os.Permissions{.Read_User, .Write_User}
PROGRAM :: PRIVATE + {.Execute_User}

// How many findings of LOG a digest has, and how much of each.
FINDINGS :: 12
FINDING_LENGTH :: 240
// How many candidates are run through the scorer again for one answer.
CONFIRMED :: 5

// lay_out writes a new team's folder. score is the scorer to copy, or "".
lay_out :: proc(dir, task, score: string) -> (problem: string) {
	entries, _ := os.read_all_directory_by_path(dir, context.temp_allocator)
	if len(entries) > 0 {
		return fmt.tprintf("%s is not empty", dir)
	}
	folders := []string{"best", "slots"}
	for name in folders[:2 if score != "" else 1] {
		path := fmt.tprintf("%s/%s", dir, name)
		if err := os.make_directory_all(path, PROGRAM); err != nil {
			return fmt.tprintf("%s cannot be made: %v", path, err)
		}
	}
	files := [][2]string{{"TASK.md", task}, {"LOG", ""}, {"DISCONFIRMED", ""}, {"ADOPTED", ""}, {"best.lock", ""}, {"log", LOG}, {"SCORES", ""}, {"verify", VERIFY}}
	for file in files[:8 if score != "" else 6] {
		path := fmt.tprintf("%s/%s", dir, file[0])
		if err := os.write_entire_file(path, file[1], PROGRAM if file[0] == "log" || file[0] == "verify" else PRIVATE); err != nil {
			return fmt.tprintf("%s cannot be written: %v", path, err)
		}
	}
	if score != "" {
		path := fmt.tprintf("%s/score", dir)
		err := os.copy_file(path, score)
		if err == nil {
			err = os.chmod(path, PROGRAM)
		}
		if err != nil {
			return fmt.tprintf("%s cannot be copied to %s: %v", score, path, err)
		}
	}
	return ""
}

Claim :: struct {
	slot, ref: string,
	score:     f64,
	met:       bool,
}

// claim_of reads a line of SCORES as ./verify writes it.
claim_of :: proc(line: string) -> (c: Claim, ok: bool) {
	head, closed, rest := strings.partition(line, "] score=")
	if closed == "" || !strings.has_prefix(head, "[slot ") {
		return
	}
	c.slot, _, _ = strings.partition(head[len("[slot "):], " ")
	score, _, more := strings.partition(rest, " met=")
	met, _, ref := strings.partition(more, " ref=")
	c.score = strconv.parse_f64(score) or_return
	c.met, c.ref = met == "1", ref
	return c, c.slot != "" && ref != "" && (met == "0" || met == "1")
}

Best :: struct {
	using claim: Claim,
	claimed:     f64,
}

// best_of is the highest score that another run of the scorer stands behind. One
// that is not reached again loses to the next claim over it. The lines of slot
// `parent` are such runs, and nobody's claim.
best_of :: proc(scores: string, verify: proc(dir, ref: string) -> (score: f64, met, ok: bool), dir: string) -> (best: Best, found: bool) {
	claims := make([dynamic]Claim, context.temp_allocator)
	lines := scores
	for line in strings.split_lines_iterator(&lines) {
		if c, ok := claim_of(line); ok && c.slot != "parent" {
			append(&claims, c)
		}
	}
	slice.stable_sort_by(claims[:], proc(a, b: Claim) -> bool {return a.score > b.score})
	tried := make([dynamic]string, context.temp_allocator)
	for c in claims {
		if len(tried) == CONFIRMED || found && c.score <= best.score {
			break
		}
		if slice.contains(tried[:], c.ref) {
			continue
		}
		append(&tried, c.ref)
		if score, met, ok := verify(dir, c.ref); ok && (!found || score > best.score) {
			best, found = {{c.slot, c.ref, score, met}, c.score}, true
		}
	}
	return
}

// verified reads what ./verify printed.
verified :: proc(output: string) -> (score: f64, ok: bool) {
	lines := output
	for line in strings.split_lines_iterator(&lines) {
		if rest := strings.trim_prefix(line, "score="); rest != line {
			number, _, _ := strings.partition(rest, " met=")
			score, ok = strconv.parse_f64(number)
		}
	}
	return
}

// quoted is a word as a shell reads it back whole.
quoted :: proc(word: string) -> string {
	inner, _ := strings.replace_all(word, "'", `'\''`, context.temp_allocator)
	return fmt.tprintf("'%s'", inner)
}

// digest is what a team without a scorer shows: its last findings, and what is in
// its folder.
digest :: proc(dir: string) -> string {
	findings := make([dynamic]string, context.temp_allocator)
	lines := read(fmt.tprintf("%s/LOG", dir))
	for line in strings.split_lines_iterator(&lines) {
		if finding := strings.trim_space(line); finding != "" {
			append(&findings, finding)
		}
	}
	b := strings.builder_make(context.temp_allocator)
	last := findings[max(0, len(findings) - FINDINGS):]
	strings.write_string(&b, "last findings in LOG:")
	if len(last) == 0 {
		strings.write_string(&b, " none yet")
	}
	for finding in last {
		fmt.sbprintf(&b, "\n  %s%s", strings.cut(finding, 0, FINDING_LENGTH), "..." if strings.rune_count(finding) > FINDING_LENGTH else "")
	}
	strings.write_string(&b, "\nin the folder:")
	entries, _ := os.read_all_directory_by_path(dir, context.temp_allocator)
	slice.sort_by(entries, proc(a, b: os.File_Info) -> bool {return a.name < b.name})
	for entry in entries {
		if entry.type == .Directory {
			files, bytes := measured(entry.fullpath)
			fmt.sbprintf(&b, "\n  %s/  %d file%s  %d bytes", entry.name, files, "" if files == 1 else "s", bytes)
		} else if entry.size > 0 && entry.name != "log" && entry.name != "team.json" {
			fmt.sbprintf(&b, "\n  %s  %d bytes", entry.name, entry.size)
		}
	}
	return strings.to_string(b)
}

@(private = "file")
measured :: proc(dir: string) -> (files: int, bytes: i64) {
	w := os.walker_create(dir)
	defer os.walker_destroy(&w)
	for info in os.walker_walk(&w) {
		if info.type == .Regular {
			files += 1
			bytes += info.size
		}
	}
	return
}
