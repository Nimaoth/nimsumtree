import std/[strutils, sequtils, strformat, unittest, random, math, sets, monotimes, times, macros, genasts]

import nimsumtree/[buffer, rope, clock, clone]

var debugLog = false
var debugFuzz = false
var logTimes = false

template prettyIt(self: untyped): untyped =
  (("\n" & self.mapIt($it).join("\n")).indent(1, "  "))

macro patch(body: untyped): Patch[Point] =
  # echo body.repr
  # # echo body.treeRepr
  # defer:
  #   echo result.repr

  proc toPoint(node: NimNode): NimNode =
    if node.kind != nnkTupleConstr or node.len != 2:
      error("Expected point tuple like (row, column)", node)
    result = newCall(bindSym"point", node[0], node[1])

  proc toRange(node: NimNode): NimNode =
    if node.kind != nnkInfix or node.len != 3 or $node[0] != "...":
      error("Expected range like (r1, c1)...(r2, c2)", node)
    result = newTree(nnkInfix, ident"...", toPoint(node[1]), toPoint(node[2]))

  proc toEdit(node: NimNode): NimNode =
    if node.kind != nnkInfix or node.len != 3 or $node[0] != "->":
      error("Expected edit like oldRange -> newRange", node)
    result = newCall(
      newTree(nnkBracketExpr, bindSym"initEdit", bindSym"Point"),
      toRange(node[1]),
      toRange(node[2]),
    )

  let stmts = if body.kind == nnkStmtList: body else: newStmtList(body)
  let edits = newNimNode(nnkBracket)
  for stmt in stmts:
    edits.add toEdit(stmt)

  result = newCall(newTree(nnkBracketExpr, bindSym"initPatch", bindSym"Point"), edits)

proc checkPatch(a: Patch[Point]) =
  var oldStart = Point.default
  var newStart = Point.default

  for edit in a.edits:
    check edit.old.a <= edit.old.b
    check edit.new.a <= edit.new.b

    check edit.old.a >= oldStart
    check edit.new.a >= newStart

    let oldCatchup: Point = edit.old.a - oldStart
    let newCatchup: Point = edit.new.a - newStart
    check oldCatchup == newCatchup

    oldStart = edit.old.b
    newStart = edit.new.b

proc checkPatch(a, b: Patch[Point]) =
  checkPatch a
  checkPatch b
  check a == b

suite "Patch.compose":

  test "0 valid patches":
    let p = patch:
      (0, 0)...(0, 5) -> (0, 0)...(0, 0)
      (0, 10)...(0, 15) -> (0, 10)...(0, 10)
    check not p.isValid

  test "1 three deletions in a line":
    let a = patch:
      (0, 0)...(0, 5) -> (0, 0)...(0, 0)
      (0, 10)...(0, 15) -> (0, 5)...(0, 5)
    let b = patch:
      (0, 10)...(0, 15) -> (0, 10)...(0, 10)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 0)...(0, 5) -> (0, 0)...(0, 0)
      (0, 10)...(0, 15) -> (0, 5)...(0, 5)
      (0, 20)...(0, 25) -> (0, 10)...(0, 10)
    checkPatch c, e

  test "2 three delections two lines":
    let a = patch:
      (0, 0)...(0, 5) -> (0, 0)...(0, 0)
      (0, 10)...(0, 15) -> (0, 5)...(0, 5)
    let b = patch:
      (1, 10)...(1, 15) -> (1, 10)...(1, 10)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 0)...(0, 5) -> (0, 0)...(0, 0)
      (0, 10)...(0, 15) -> (0, 5)...(0, 5)
      (1, 10)...(1, 15) -> (1, 10)...(1, 10)
    checkPatch c, e

  test "3 - disjoint forward order":
    let a = patch:
      (0, 0)...(0, 3) -> (0, 0)...(0, 0)
    let b = patch:
      (0, 6)...(0, 8) -> (0, 6)...(0, 6)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 0)...(0, 3) -> (0, 0)...(0, 0)
      (0, 9)...(0, 11) -> (0, 6)...(0, 6)
    checkPatch c, e

  test "4 - disjoint reverse order":
    let a = patch:
      (0, 8)...(0, 11) -> (0, 8)...(0, 8)
    let b = patch:
      (0, 1)...(0, 2) -> (0, 1)...(0, 1)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 1)...(0, 2) -> (0, 1)...(0, 1)
      (0, 8)...(0, 11) -> (0, 7)...(0, 7)
    checkPatch c, e

  test "5 - touching boundaries":
    let a = patch:
      (0, 2)...(0, 5) -> (0, 2)...(0, 2)
    let b = patch:
      (0, 2)...(0, 4) -> (0, 2)...(0, 2)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 2)...(0, 7) -> (0, 2)...(0, 2)
    checkPatch c, e

  test "6 - full overlap same span":
    let a = patch:
      (0, 4)...(0, 9) -> (0, 4)...(0, 6)
    let b = patch:
      (0, 4)...(0, 6) -> (0, 4)...(0, 4)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 4)...(0, 9) -> (0, 4)...(0, 4)
    checkPatch c, e

  test "7 - insertion then deletion overlap":
    let a = patch:
      (0, 5)...(0, 5) -> (0, 5)...(0, 9)
    let b = patch:
      (0, 6)...(0, 8) -> (0, 6)...(0, 6)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 5)...(0, 5) -> (0, 5)...(0, 7)
    checkPatch c, e

  test "8 - deletion then insertion at boundary":
    let a = patch:
      (0, 3)...(0, 7) -> (0, 3)...(0, 3)
    let b = patch:
      (0, 3)...(0, 3) -> (0, 3)...(0, 5)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 3)...(0, 7) -> (0, 3)...(0, 5)
    checkPatch c, e

  test "9 - three edits mixed overlap":
    let a = patch:
      (0, 1)...(0, 3) -> (0, 1)...(0, 1)
      (0, 6)...(0, 6) -> (0, 4)...(0, 7)
      (0, 10)...(0, 12) -> (0, 11)...(0, 11)
    let b = patch:
      (0, 0)...(0, 1) -> (0, 0)...(0, 0)
      (0, 4)...(0, 6) -> (0, 3)...(0, 3)
      (0, 8)...(0, 8) -> (0, 5)...(0, 7)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 0)...(0, 3) -> (0, 0)...(0, 0)
      (0, 6)...(0, 6) -> (0, 3)...(0, 4)
      (0, 7)...(0, 7) -> (0, 5)...(0, 7)
      (0, 10)...(0, 12) -> (0, 10)...(0, 10)
    checkPatch c, e

  test "10 - three edits reordered and intersecting":
    let a = patch:
      (0, 0)...(0, 2) -> (0, 0)...(0, 1)
      (0, 5)...(0, 5) -> (0, 4)...(0, 6)
      (0, 9)...(0, 11) -> (0, 10)...(0, 10)
    let b = patch:
      (0, 1)...(0, 3) -> (0, 1)...(0, 1)
      (0, 6)...(0, 7) -> (0, 4)...(0, 4)
      (0, 8)...(0, 8) -> (0, 5)...(0, 6)
    let c = a.compose(b.edits)
    let e = patch:
      (0, 0)...(0, 4) -> (0, 0)...(0, 1)
      (0, 5)...(0, 6) -> (0, 2)...(0, 4)
      (0, 7)...(0, 7) -> (0, 5)...(0, 6)
      (0, 9)...(0, 11) -> (0, 8)...(0, 8)
    checkPatch c, e
