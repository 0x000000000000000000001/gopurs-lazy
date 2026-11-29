package Data_Lazy

import (
	"gopurs/output/gopurs_runtime"
)

func Defer(thunk gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.LazyDeferFunc(thunk)
}

func Force(l gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.LazyForce(l)
}
