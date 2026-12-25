package port

import "../wire"
import "core:mem/virtual"
import "core:os"
import "core:strings"
import "core:testing"

@(private = "file")
LISP :: `;;; A cell.
(in-package #:x)
#| not (read |#
(defparameter *kinds* '("new" "old") "What there is.")
(defconstant +most+ 9)
(defvar *seen* nil)
(defparameter *later* (compute-it))
(nlk:define-contract nested ("size" :number))
(nlk:define-contract sell-arguments
  (:doc "Sells a thing.")
  (:unknown :refuse)
  ("thing" :text :required t :doc "what")
  ("kind" :string :options *kinds* :default "odd")
  ("in" :array :of nested)
  ("tags" :array :of :string)
  ("rest" :any))
;; Above the callee.
(defun price (thing) "Its \"price\"." (list thing #\( #\Space))
(defun sell (call) (price call) (nlk:json-value call "thing"))
(defparameter *find-schema*
  (tool-schema "Finds." '(("query" "string" "words" t) ("limit" "integer" "how many"))))
(defun read-settings (values table) values)
(nle:define-cell :shop
  (:section ("tools" "shop")
    (:guide "ask the shop")
    ("api_key" :secret :doc "inline")
    ("api_key_env" :env :default "SHOP_KEY")
    ("api_key_file" :path)
    ("limit" :integer :min 1 :default +most+)
    ("kinds" :list :default *kinds*)
    ("on" :boolean :default nil)
    ("log_file" :path)
    ("mode" :choice :options '("a" "b") :default "a")
    (:any-of "limit" "mode"))
  (:settings #'read-settings)
  (:tool "sell" (nlk:contract 'sell-arguments) #'sell)
  (:tool "find" *find-schema* (lambda (call) (find-it call)))
  (:tool "odd" (computed) #'odd)
  (:command "shop-list" 'list-shop :description (format nil "at most ~d" +most+))
  (:hook :round #'each-round)
  (:help :shop "shop: sells things" "Call sell."))
`

@(private = "file")
file_of :: proc(made: Result, name: string) -> string {
	for file in made.files {
		if file[0] == name {
			return file[1]
		}
	}
	return ""
}

@(test)
what_a_lisp_cell_declares_is_written_and_the_rest_is_listed :: proc(t: ^testing.T) {
	arena: virtual.Arena
	defer virtual.arena_destroy(&arena)
	context.allocator = virtual.arena_allocator(&arena)
	folder, _ := os.make_directory_temp("", "nodecode-Shop-*", context.allocator)
	defer os.remove_all(folder)
	_ = os.write_entire_file(strings.concatenate({folder, "/cell.lisp"}), LISP)
	_ = os.write_entire_file(strings.concatenate({folder, "/x.asd"}), `(asdf:defsystem "x" :description "Sells
  things." :depends-on ("y"))`)
	made, problem := port(folder, "shop")
	testing.expect_value(t, problem, "")

	manifest, ok := wire.parse(file_of(made, "cell.json"))
	testing.expect(t, ok)
	testing.expect_value(t, wire.str(manifest, "description"), "Sells things.")
	encoded :: proc(value: wire.Value) -> string {
		b := strings.builder_make()
		wire.encode(&b, value)
		return strings.to_string(b)
	}
	testing.expect_value(t, encoded(wire.at(manifest, "settings")), `{"api_key":{"doc":"inline","env":"SHOP_KEY","type":"secret"},"kinds":{"default":["new","old"],"items":{"type":"string"},"type":"array"},"limit":{"default":9,"minimum":1,"type":"integer"},"log_file":{"type":"string"},"mode":{"default":"a","enum":["a","b"],"type":"string"},"on":{"default":false,"type":"boolean"}}`)
	testing.expect_value(t, encoded(wire.at(manifest, "tools", "sell")), `{"description":"Sells a thing.","parameters":{"additionalProperties":false,"properties":{"in":{"items":{"properties":{"size":{"type":"number"}},"type":"object"},"type":"array"},"kind":{"enum":["new","old"],"type":"string"},"rest":{},"tags":{"items":{"type":"string"},"type":"array"},"thing":{"description":"what","minLength":1,"type":"string"}},"required":["thing"],"type":"object"}}`)
	testing.expect_value(t, encoded(wire.at(manifest, "tools", "find", "parameters")), `{"properties":{"limit":{"description":"how many","type":"integer"},"query":{"description":"words","type":"string"}},"required":["query"],"type":"object"}`)
	testing.expect_value(t, encoded(wire.at(manifest, "commands")), `{"shop_list":"at most 9"}`)
	// What cannot be read is left out, so that the cell is refused until it is written.
	testing.expect(t, wire.at(manifest, "tools", "odd", "parameters") == nil)

	source := file_of(made, "shop.odin")
	for part in ([]string {
		"// What there is.\n@(rodata)\nKINDS := []string{\n\t\"new\",",
		"MOST :: 9\n",
		"tool_sell :: proc(call: own.Sell_Call) -> cell.Answer {\n\treturn sell(call)\n}",
		"return find_answer(call)",
		"tool_odd :: proc(call: own.Odd_Call) -> cell.Answer",
		"command_shop_list :: proc(args: string) -> cell.Answer {\n\treturn list_shop(args)\n}",
	}) {
		testing.expect(t, strings.contains(source, part), source)
	}
	testing.expect(t, strings.contains(file_of(made, "SKILL.md"), "description: \"sells things\"\n---\n\nCall sell."))

	left := file_of(made, "PORT.md")
	for part in ([]string{"(defvar *seen* nil)", ";; Above the callee.\n(defun price", "It hooks `:round`", "The parameters of the tool `odd`", "The default of `kind`, \"odd\", is none of its choices", "`(:any-of \"limit\" \"mode\")`", "| `nlk:json-value` |", "were under `tools.shop`", "(lambda (call) (find-it call))"}) {
		testing.expectf(t, strings.contains(left, part), "%s\n is not in\n%s", part, left)
	}
	testing.expect(t, strings.contains(left, "(defparameter *later* (compute-it))"), left)
	testing.expect(t, strings.index(left, "### price") < strings.index(left, "### sell") && strings.index(left, "### price") > 0)
	testing.expect(t, !strings.contains(left, "### most") && !strings.contains(left, "### kinds"))
}

@(test)
what_is_not_a_cell_is_said_to_be_none :: proc(t: ^testing.T) {
	arena: virtual.Arena
	defer virtual.arena_destroy(&arena)
	context.allocator = virtual.arena_allocator(&arena)
	folder, _ := os.make_directory_temp("", "nc-none-*", context.allocator)
	defer os.remove_all(folder)
	_, problem := port(folder, "x")
	testing.expect(t, strings.contains(problem, "has no Lisp files"), problem)
	path := strings.concatenate({folder, "/cell.lisp"})
	_ = os.write_entire_file(path, "(defun f ())")
	_, problem = port(folder, "x")
	testing.expect(t, strings.contains(problem, "none of its files has a define-cell"), problem)
	_ = os.write_entire_file(path, "(ok)\n\n(defun f (")
	_, problem = port(folder, "x")
	testing.expect(t, strings.contains(problem, "cannot be followed from line 3"), problem)
	testing.expect_value(t, cell_name("/a/nodecode-Lamp/"), "lamp")
	testing.expect_value(t, identifier("nlk::*tool_x*"), "do_tool_x")
	testing.expect_value(t, identifier("ready-p?"), "ready_p")
	testing.expect_value(t, identifier("return"), "do_return")
}
