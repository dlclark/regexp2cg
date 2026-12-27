package main

import (
	"math"

	"github.com/dlclark/regexp2/v2/syntax"
)

func (c *converter) emitExecuteNestedLoop(rm *regexpData, node *syntax.RegexNode) {
	child := node.Children[0]
	lazy := child.T == syntax.NtOnelazy || child.T == syntax.NtNotonelazy || child.T == syntax.NtSetlazy
	start := rm.reserveName("nestedStart")
	loop := rm.reserveName("nestedLoop")
	rm.addLocalDec("var " + start + " int")
	rm.addLocalDec("var " + loop + " regexp2.NestedLoop")

	// Count the matching run once, then use its length to enumerate the
	// distinct positions at which the rest of the expression can start.
	c.transferSliceStaticPosToPos(rm, false)
	c.writeLineFmt("%s = pos", start)
	run := *child
	run.M = 0
	run.N = int(min(int64(child.N)*int64(node.N), math.MaxInt32))
	c.emitExecuteSingleCharAtomicLoop(rm, &run, true)
	op, limit := "+", "pos - "+start
	if node.Options&syntax.RightToLeft != 0 {
		op, limit = "-", start+" - pos"
	}
	c.writeLineFmt("if !%s.Init(%d, %d, %d, %d, %s, %t) {", loop, child.M, child.N, node.M, node.N, limit, lazy)
	c.emitExecuteGoto(rm, rm.doneLabel)
	c.writeLine("}")

	if !rm.Analysis.IsAtomicByAncestor(node) {
		backtrack := rm.reserveName("NestedBacktrack")
		matched := rm.reserveName("NestedMatched")
		c.emitExecuteGoto(rm, matched)
		c.emitMarkLabel(rm, backtrack, false)
		c.emitTimeoutCheckIfNeeded(rm)

		// An enclosing loop can overwrite our locals before backtracking.
		inLoop := rm.Analysis.IsInLoop(node)
		crawl := ""
		if inLoop {
			if rm.expressionHasCaptures {
				c.emitUncaptureUntil("r.StackPop()")
			}
			c.writeLineFmt("%s = %s.Restore(r)", start, loop)
		} else if rm.expressionHasCaptures {
			crawl = rm.reserveName("nestedCrawl")
			rm.addLocalDec("var " + crawl + " int")
			c.emitUncaptureUntil(crawl)
		}
		c.writeLineFmt("if !%s.Next(%t) {", loop, lazy)
		c.emitExecuteGoto(rm, rm.doneLabel)
		c.writeLine("}")
		c.emitMarkLabel(rm, matched, false)
		if inLoop {
			c.writeLineFmt("if err := %s.Save(r, %s); err != nil { return err }", loop, start)
			if rm.expressionHasCaptures {
				c.emitStackPush(0, "r.Crawlpos()")
			}
		} else if crawl != "" {
			c.writeLineFmt("%s = r.Crawlpos()", crawl)
		}
		rm.doneLabel = backtrack
	}
	c.writeLineFmt("pos = %s %s int(%s.Length(%t))", start, op, loop, lazy)
	c.sliceInputSpan(rm, false)
}
