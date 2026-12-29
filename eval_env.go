//
// Copyright (c) 2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"fmt"
	"math"
	"sort"
	"strings"

	"github.com/markkurossi/scheme/types"
)

// LibraryInfo defines Scheme library with builtin functions.
type LibraryInfo struct {
	Name     []string
	Builtins [][]Builtin
}

func (lib LibraryInfo) String() string {
	return fmt.Sprintf("(%s)", strings.Join(lib.Name, " "))
}

// Match tests if library matches the input spec.
func (lib *LibraryInfo) Match(spec []Value) bool {
	for i, v := range spec {
		if i >= len(lib.Name) {
			return false
		}
		if lib.Name[i] != v.Scheme() {
			return false
		}
	}
	return true
}

var libraries = []LibraryInfo{
	{
		Name: []string{"rnrs", "base"},
		Builtins: [][]Builtin{
			booleanBuiltins,
			characterBuiltins,
			listBuiltins,
			numberBuiltins,
			procedureBuiltins,
			stringBuiltins,
			symbolBuiltins,
			vectorBuiltins,
			loadBuiltins,
			vmBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "bytevectors"},
		Builtins: [][]Builtin{
			rnrsBytevectorBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "eval"},
		Builtins: [][]Builtin{
			rnrsEvalBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "files"},
		Builtins: [][]Builtin{
			rnrsFilesBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "io", "ports"},
		Builtins: [][]Builtin{
			rnrsIOPortsBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "io", "simple"},
		Builtins: [][]Builtin{
			rnrsIOSimpleBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "mutable-pairs"},
		Builtins: [][]Builtin{
			rnrsMutablePairsBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "mutable-strings"},
		Builtins: [][]Builtin{
			rnrsMutableStringsBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "programs"},
		Builtins: [][]Builtin{
			rnrsProgramsBuiltins,
		},
	},
	{
		Name: []string{"rnrs", "unicode"},
		Builtins: [][]Builtin{
			rnrsUnicodeBuiltins,
		},
	},

	{
		Name: []string{"scheme", "debug"},
		Builtins: [][]Builtin{
			schemeDebugBuiltins,
		},
	},
	{
		Name: []string{"scheme", "eval"},
		Builtins: [][]Builtin{
			schemeEvalBuiltins,
		},
	},
	{
		Name: []string{"scheme", "io", "simple"},
		Builtins: [][]Builtin{
			schemeIOSimpleBuiltins,
		},
	},

	{
		Name: []string{"srfi", "28"},
		Builtins: [][]Builtin{
			srfi28Builtins,
		},
	},
	{
		Name: []string{"srfi", "98"},
		Builtins: [][]Builtin{
			srfi98Builtins,
		},
	},
}

// EvalEnv implements the top-level Scheme environment (report
// environment or a collection of imported libraries).
type EvalEnv struct {
	scm     *Scheme
	macros  map[string]*Macro
	symbols map[string]*Symbol
}

// NewEvalEnv creates a new environment.
func NewEvalEnv(scm *Scheme) *EvalEnv {
	return &EvalEnv{
		scm:     scm,
		macros:  make(map[string]*Macro),
		symbols: make(map[string]*Symbol),
	}
}

// AddLibraries adds matching symbols from the library, specified by
// spec.
func (env *EvalEnv) AddLibraries(spec []Value, symbols map[string]bool) error {
	for _, lib := range libraries {
		if !lib.Match(spec) {
			continue
		}
		for _, bins := range lib.Builtins {
			for _, builtin := range bins {
				if symbols == nil || symbols[builtin.Name] {
					err := env.DefineBuiltin(lib.Name, builtin)
					if err != nil {
						return err
					}
				} else {
					fmt.Printf("skipping %v\n", builtin.Name)
				}
			}
		}
	}
	return nil
}

func (env *EvalEnv) String() string {
	var names []string

	for k := range env.macros {
		names = append(names, k)
	}
	for k := range env.symbols {
		names = append(names, k)
	}
	sort.Strings(names)

	return fmt.Sprintf("#<environment %v>", strings.Join(names, " "))
}

// Scheme implements Value.Scheme.
func (env *EvalEnv) Scheme() string {
	return fmt.Sprintf("#<environment %p>", env)
}

// Eq implements Value.Eq.
func (env *EvalEnv) Eq(o Value) bool {
	return env.Equal(o)
}

// Equal implements Value.Equal.
func (env *EvalEnv) Equal(o Value) bool {
	oenv, ok := o.(*EvalEnv)
	return ok && env == oenv
}

// Type implements Value.Type.
func (env *EvalEnv) Type() *types.Type {
	return types.Env
}

// Unbox implements Value.Unbox.
func (env *EvalEnv) Unbox() (Value, *types.Type) {
	return env, env.Type()
}

// Intern interns the name and returns the interned symbol.
func (env *EvalEnv) Intern(name string) *Symbol {
	id, ok := env.symbols[name]
	if !ok {
		id = &Symbol{
			Name:       name,
			GlobalType: types.Unspecified,
		}
		env.symbols[name] = id
	}
	return id
}

// DefineBuiltins defines the built-in functions, defined in the
// argument array.
func (env *EvalEnv) DefineBuiltins(libName []string, builtins []Builtin) error {
	for _, bi := range builtins {
		err := env.DefineBuiltin(libName, bi)
		if err != nil {
			return err
		}
	}
	return nil
}

// DefineBuiltin defines a built-in native function.
func (env *EvalEnv) DefineBuiltin(libName []string, builtin Builtin) error {
	if builtin.Return == nil {
		return fmt.Errorf("builtin %v: no return type defined", builtin.Name)
	}
	if len(builtin.Doc.Doc) == 0 && !env.scm.Params.NoScmdocs {
		doc, ok := env.scm.scmdocs[builtin.Name]
		if !ok {
			return fmt.Errorf("no builtin documentation for %v", builtin.Name)
		}
		builtin.Doc = doc
		if len(builtin.Doc.Library) == 0 && len(libName) > 0 {
			builtin.Doc.Library =
				fmt.Sprintf("(%v)", strings.Join(libName, " "))
		}
	}

	var minArgs, maxArgs int
	var usage []*TypedName
	var rest bool

	for _, arg := range builtin.Args {
		typ, name, err := types.Parse(arg)
		if err != nil {
			return fmt.Errorf("%v %v: %v", builtin.Name, builtin.Args, err)
		}
		usage = append(usage, &TypedName{
			Name: name,
			Type: typ,
		})
		maxArgs++
		if typ.Kind == types.Fixed {
			minArgs++
		}
		if typ.Kind == types.Rest {
			rest = true
		}
	}
	if rest {
		maxArgs = math.MaxInt
	}

	args := Args{
		Min:   minArgs,
		Max:   maxArgs,
		Fixed: usage,
	}

	lambda := &Lambda{
		Impl: &LambdaImpl{
			Name:         builtin.Name,
			Permissions:  builtin.Permissions,
			Args:         args,
			Return:       builtin.Return,
			Native:       builtin.Native,
			Parametrizer: builtin.Parametrize,
			Doc:          builtin.Doc,
		},
	}
	sym := env.Intern(builtin.Name)
	sym.GlobalType = lambda.Type()
	sym.Global = lambda
	sym.Flags |= FlagDefined
	sym.Flags |= builtin.Flags

	for _, alias := range builtin.Aliases {
		as := env.Intern(alias)
		as.GlobalType = sym.GlobalType
		as.Global = sym.Global
		as.Flags = sym.Flags
	}

	return nil
}
