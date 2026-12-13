package lazy

import "gopurs/output/gopurs_runtime"

// ABI contract: gopurs compiler passes (LazyOps) rely on gopurs_runtime's
// lazy memoization representation via LazyDeferFunc and LazyForce.

func Defer(thunk gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.LazyDeferFunc(thunk)
}

func Force(l gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.LazyForce(l)
}
