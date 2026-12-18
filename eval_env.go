//
// Copyright (c) 2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"fmt"

	"github.com/markkurossi/scheme/types"
)

// EvalEnv implements the top-level Scheme environment (report
// environment or a collection of imported libraries).
type EvalEnv struct {
	macros  map[string]*Macro
	symbols map[string]*Symbol
}

func (env *EvalEnv) Scheme() string {
	return fmt.Sprintf("#<environment %p>", env)
}

func (env *EvalEnv) Eq(o Value) bool {
	return env.Equal(o)
}

func (env *EvalEnv) Equal(o Value) bool {
	oenv, ok := o.(*EvalEnv)
	return ok && env == oenv
}

func (env *EvalEnv) Type() *types.Type {
	return types.Env
}

func (env *EvalEnv) Unbox() (Value, *types.Type) {
	return env, env.Type()
}
