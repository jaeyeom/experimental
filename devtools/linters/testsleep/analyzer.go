// Package testsleep reports fixed-duration waits in Go tests.
//
// A test that waits a fixed time is flaky when the wait is too short under
// load, and slow when it is long enough, because every run pays for it.
// Waiting on the condition itself returns as soon as the condition holds, and
// its timeout only bounds the failure case.
//
// In a _test.go file the analyzer reports:
//
//   - time.Sleep(d), unless d is a constant zero, which only yields;
//   - a receive from time.After, time.Tick, or a new timer or ticker's
//     channel outside a select case;
//   - a select whose every case receives from such a timer.
//
// It allows:
//
//   - a wait inside a loop that can end on a condition: a for loop with a
//     condition that is not a fixed count, or a loop whose body returns or
//     breaks or jumps out of it. That is a poll, and the wait is its interval;
//   - a timer case in a select that also waits on something else, where the
//     timer bounds that wait;
//   - anything inside a function literal passed to synctest.Test, where time
//     is fake and a sleep returns as soon as every goroutine is blocked;
//   - a reviewed exception: //nolint:testsleep // <reason>.
//
// A loop in an enclosing function does not cover a function literal: a
// goroutine that sleeps runs on its own. Waits reached through a function in
// another file are not followed.
package testsleep

import (
	"go/ast"
	"go/constant"
	"go/token"
	"go/types"
	"strings"

	"golang.org/x/tools/go/analysis"
	"golang.org/x/tools/go/types/typeutil"
)

// Analyzer reports fixed-duration waits in Go tests.
var Analyzer = &analysis.Analyzer{
	Name: "testsleep",
	Doc:  "report fixed-duration sleeps in Go tests; wait on the condition instead",
	Run:  run,
}

const advice = " waits a fixed time in a test; it flakes when too short and slows every run when long enough. " +
	"Wait on the condition instead: a channel or sync primitive in a select with a timeout, " +
	"a poll loop that exits once the condition holds, or testing/synctest for code that waits on time. " +
	"For a reviewed exception: //nolint:testsleep // <reason>"

func run(pass *analysis.Pass) (any, error) {
	for _, file := range pass.Files {
		name := pass.Fset.Position(file.Pos()).Filename
		if !strings.HasSuffix(name, "_test.go") || ast.IsGenerated(file) {
			continue
		}
		c := checker{pass}
		for _, decl := range file.Decls {
			if fn, ok := decl.(*ast.FuncDecl); ok && fn.Body != nil {
				c.check(fn.Body, false)
			}
		}
	}
	return nil, nil
}

type checker struct{ pass *analysis.Pass }

// check walks one function body. poll reports whether a loop of this
// function that can end on a condition encloses node.
func (c checker) check(node ast.Node, poll bool) {
	ast.Inspect(node, func(n ast.Node) bool { return c.visit(n, poll) })
}

// visit checks one node and reports whether to descend into it.
func (c checker) visit(n ast.Node, poll bool) bool {
	switch n := n.(type) {
	case *ast.FuncLit:
		c.check(n.Body, false)
		return false
	case *ast.ForStmt:
		c.check(n.Body, poll || c.isPoll(n))
		return false
	case *ast.RangeStmt:
		c.check(n.Body, poll || c.isPoll(n))
		return false
	case *ast.SelectStmt:
		c.checkSelect(n, poll)
		return false
	case *ast.CallExpr:
		// Inside synctest.Test, time is fake.
		if c.isFunc(n, "testing/synctest", "Test") {
			return false
		}
		if !poll && c.isFunc(n, "time", "Sleep") && !c.isZero(n.Args[0]) {
			c.pass.Reportf(n.Pos(), "time.Sleep%s", advice)
		}
	case *ast.UnaryExpr:
		if name := c.timer(n); name != "" && !poll {
			c.pass.Reportf(n.Pos(), "<-%s%s", name, advice)
		}
	}
	return true
}

// checkSelect reports a select that waits on timers only. A case's receive
// is a wait the select bounds, so only the case bodies are checked further.
func (c checker) checkSelect(sel *ast.SelectStmt, poll bool) {
	if !poll && c.timersOnly(sel) {
		c.pass.Reportf(sel.Pos(), "select on timers only%s", advice)
	}
	for _, clause := range sel.Body.List {
		for _, stmt := range clause.(*ast.CommClause).Body {
			c.check(stmt, poll)
		}
	}
}

// isFunc reports whether call statically calls the function pkg.name.
func (c checker) isFunc(call *ast.CallExpr, pkg, name string) bool {
	fn := typeutil.StaticCallee(c.pass.TypesInfo, call)
	return fn != nil && fn.Pkg() != nil && fn.Pkg().Path() == pkg && fn.Name() == name
}

func (c checker) isZero(expr ast.Expr) bool {
	v := c.pass.TypesInfo.Types[expr].Value
	return v != nil && v.Kind() == constant.Int && constant.Sign(v) == 0
}

// timer returns the time function that makes the channel expr receives
// from, or "" when expr is not a receive from a fixed timer.
func (c checker) timer(expr ast.Expr) string {
	recv, ok := ast.Unparen(expr).(*ast.UnaryExpr)
	if !ok || recv.Op != token.ARROW {
		return ""
	}
	ch := ast.Unparen(recv.X)
	if sel, ok := ch.(*ast.SelectorExpr); ok && sel.Sel.Name == "C" {
		ch = ast.Unparen(sel.X)
		for _, fn := range []string{"NewTimer", "NewTicker"} {
			if call, ok := ch.(*ast.CallExpr); ok && c.isFunc(call, "time", fn) {
				return "time." + fn
			}
		}
		return ""
	}
	for _, fn := range []string{"After", "Tick"} {
		if call, ok := ch.(*ast.CallExpr); ok && c.isFunc(call, "time", fn) {
			return "time." + fn
		}
	}
	return ""
}

// timersOnly reports whether every case of sel receives from a fixed timer.
// A default case, a send, or a receive from another channel ends the wait on
// something else.
func (c checker) timersOnly(sel *ast.SelectStmt) bool {
	for _, clause := range sel.Body.List {
		var recv ast.Expr
		switch comm := clause.(*ast.CommClause).Comm.(type) {
		case *ast.ExprStmt:
			recv = comm.X
		case *ast.AssignStmt:
			recv = comm.Rhs[0]
		}
		if recv == nil || c.timer(recv) == "" {
			return false
		}
	}
	return len(sel.Body.List) > 0
}

// isPoll reports whether loop can end on a condition: a for loop whose
// condition is not a fixed count, or a loop whose body leaves it.
func (c checker) isPoll(loop ast.Stmt) bool {
	var body *ast.BlockStmt
	switch l := loop.(type) {
	case *ast.ForStmt:
		if l.Cond != nil && !c.isCounted(l) {
			return true
		}
		body = l.Body
	case *ast.RangeStmt:
		body = l.Body
	}
	return leaves(body, innerLabels(body), 0)
}

// isCounted reports whether loop is `for i := 0; i < n; i++` with n a
// constant: its condition reads only constants and the variables its init
// statement assigns, so it ends after a fixed number of rounds whatever the
// code under test does.
func (c checker) isCounted(loop *ast.ForStmt) bool {
	init, ok := loop.Init.(*ast.AssignStmt)
	if !ok {
		return false
	}
	counters := map[types.Object]bool{}
	for _, lhs := range init.Lhs {
		if id, ok := lhs.(*ast.Ident); ok {
			counters[c.pass.TypesInfo.ObjectOf(id)] = true
		}
	}
	counted := true
	ast.Inspect(loop.Cond, func(n ast.Node) bool {
		if !counted {
			return false
		}
		if expr, ok := n.(ast.Expr); ok && c.pass.TypesInfo.Types[expr].Value != nil {
			return false
		}
		switch n := n.(type) {
		case *ast.Ident:
			counted = counters[c.pass.TypesInfo.ObjectOf(n)]
		case *ast.BinaryExpr, *ast.ParenExpr, *ast.UnaryExpr:
		default:
			counted = n == nil
		}
		return counted
	})
	return counted
}

// innerLabels returns the labels declared inside a loop body. A break or
// goto naming one of them stays inside the loop.
func innerLabels(body *ast.BlockStmt) map[string]bool {
	labels := map[string]bool{}
	ast.Inspect(body, func(n ast.Node) bool {
		switch n := n.(type) {
		case *ast.FuncLit:
			return false
		case *ast.LabeledStmt:
			labels[n.Label.Name] = true
		}
		return true
	})
	return labels
}

// leaves reports whether node holds a branch out of the loop it belongs to: a
// return, a break or goto naming a label outside the loop, or an unlabeled
// break at depth 0. depth counts the statements between node and the loop
// that an unlabeled break would leave instead.
func leaves(node ast.Node, inner map[string]bool, depth int) bool {
	found := false
	ast.Inspect(node, func(n ast.Node) bool {
		if found {
			return false
		}
		switch s := n.(type) {
		case *ast.FuncLit:
			return false
		case *ast.ReturnStmt:
			found = true
		case *ast.BranchStmt:
			switch {
			case s.Tok != token.BREAK && s.Tok != token.GOTO:
			case s.Label != nil:
				found = !inner[s.Label.Name]
			default:
				found = depth == 0
			}
		case *ast.ForStmt, *ast.RangeStmt, *ast.SwitchStmt, *ast.TypeSwitchStmt, *ast.SelectStmt:
			if n != node {
				found = leaves(s, inner, depth+1)
				return false
			}
		}
		return true
	})
	return found
}
