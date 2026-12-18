//
// Copyright (c) 2025-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"fmt"
)

// MacroEnv implements environment for eval.
type MacroEnv struct {
	env      *EvalEnv
	bindings map[string]Value
}

// NewMacroEnv creates a new eval environment. The argument scm is
// optional.
func NewMacroEnv(env *EvalEnv) *MacroEnv {
	return &MacroEnv{
		env:      env,
		bindings: make(map[string]Value),
	}
}

// Set sets the named value in the environment.
func (env *MacroEnv) Set(name string, v Value) {
	env.bindings[name] = v
}

// Get gets the named value from the environment.
func (env *MacroEnv) Get(name string) (Value, bool) {
	v, ok := env.bindings[name]
	if ok {
		return v, ok
	}
	if env.env == nil {
		return nil, false
	}
	id, ok := env.env.symbols[name]
	if !ok {
		return nil, false
	}
	return id.Global, true
}

// Eval evaluates the value in the environment.
func (env *MacroEnv) Eval(value Value) (Value, error) {
	switch v := value.(type) {
	case *Number:
		unboxed, _ := Unbox(v)
		return unboxed, nil

	case *BigInt, *Bytevector, *Port, *Vector, Boolean, Character, Float, Int,
		String:
		return v, nil

	case *Symbol:
		iv, ok := env.Get(v.Name)
		if !ok {
			return nil, fmt.Errorf("undefined symbol '%v'", v.Name)
		}
		return iv, nil

	case Pair:
		list, ok := ListPairs(v)
		if !ok {
			return v, nil
		}
		length := len(list)
		if IsSymbol(v.Car(), "quote") {
			if length != 2 {
				return nil, v.Errorf("invalid quote: %v", v)
			}
			quoted, _ := Unbox(list[1].Car())
			return quoted, nil
		}
		if IsSymbol(v.Car(), "quasiquote") {
			if length != 2 {
				return nil, v.Errorf("invalid quasiquote: %v", v)
			}
			quoted, _ := Unbox(list[1].Car())
			return evalQuasiquote(1, quoted, env)
		}
		if IsSymbol(v.Car(), "unquote") ||
			IsSymbol(v.Car(), "unquote-splicing") {
			return v, nil
		}
		return nil, v.Errorf("eval: call not supported: %v", v)

	default:
		return nil, fmt.Errorf("eval: %v[%T] not supported", v, v)
	}
}

func evalQuasiquote(level int, value Value, env *MacroEnv) (Value, error) {
	switch v := value.(type) {
	case Pair:
		list, ok := ListPairs(v)
		if !ok {
			return v, nil
		}
		var lb ListBuilder

	list:
		for _, p := range list {
			item := p.Car()

			lvl, kw, qv := unquote(item)
			if lvl == level {
				switch kw {
				case "unquote":
					unquoted, err := env.Eval(qv)
					if err != nil {
						return nil, err
					}
					lb.AddPair(NewLocationPair(p.From(), p.To(), unquoted, nil))

				case "unquote-splicing":
					unquoted, err := env.Eval(qv)
					if err != nil {
						return nil, err
					}
					uqlist, ok := ListPairs(unquoted)
					if !ok {
						// XXX error location
						return nil, p.Errorf("invalid unquote-splicing")
					}
					for _, uqp := range uqlist {
						lb.AddPair(NewLocationPair(uqp.From(), uqp.To(),
							uqp.Car(), nil))
					}
				}
				continue list
			}

			pair, ok := item.(Pair)

			if !ok {
				lb.AddPair(NewLocationPair(p.From(), p.To(), item, nil))
				continue
			}
			ilist, ok := ListPairs(pair)
			if !ok {
				lb.AddPair(NewLocationPair(pair.From(), pair.To(), item, nil))
				continue
			}

			if IsSymbol(pair.Car(), "quasiquote") {
				if len(ilist) != 2 {
					return nil, pair.Errorf("invalid quasiquote")
				}
				quoted, _ := Unbox(ilist[1].Car())
				unquoted, err := evalQuasiquote(level+1, quoted, env)
				if err != nil {
					return nil, err
				}
				lb.AddPair(NewLocationPair(pair.From(), pair.To(), unquoted, nil))
			}
		}
		return lb.B(), nil

	default:
		return nil, fmt.Errorf("eval: invalid quasiquote: %v[%T]", v, v)
	}
}

func unquote(value Value) (int, string, Value) {
	var keyword string

	for level := 0; ; level++ {
		pair, ok := value.(Pair)
		if !ok {
			return level, keyword, value
		}
		next, ok := pair.Cdr().(Pair)
		if !ok || next.Cdr() != nil {
			return level, keyword, value
		}
		if IsSymbol(pair.Car(), "unquote") {
			keyword = "unquote"
		} else if IsSymbol(pair.Car(), "unquote-splicing") {
			keyword = "unquote-splicing"
		} else {
			return level, keyword, value
		}
		value = next.Car()
	}
}
