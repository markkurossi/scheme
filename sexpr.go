//
// Copyright (c) 2022-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"errors"
	"fmt"
	"io"
	"strconv"
	"strings"
)

// ErrSexprNext signals the S-expression parser to parse the next
// expression. This error can be returned from the SexprParser.Filter.
var ErrSexprNext = errors.New("next-sexpr")

// SexprSource defines s-expression source interface.
type SexprSource interface {
	Next() (Value, error)
}

// SexprVender implements SexprSource for a pre-defined array of
// s-expressions.
type SexprVender struct {
	Values []Value
}

// Next implements SexprSource.Next.
func (v *SexprVender) Next() (Value, error) {
	if len(v.Values) == 0 {
		return nil, io.EOF
	}
	sexpr := v.Values[0]
	v.Values = v.Values[1:]

	return sexpr, nil
}

// NewSexprVender creates a new SexprVender for the s-expression in.
func NewSexprVender(in []Value) SexprSource {
	return &SexprVender{
		Values: in,
	}
}

// SexprParser implements S-expression parser.
type SexprParser struct {
	lexer        *Lexer
	InfiniteRPar bool
	MissingRPar  int
	Filter       func(v Value) (Value, error)
}

// NewSexprParser creates a new parser for the input file.
func NewSexprParser(source string, in io.Reader) *SexprParser {
	return &SexprParser{
		lexer: NewLexer(source, in),
		Filter: func(v Value) (Value, error) {
			return v, nil
		},
	}
}

// From returns the parser's current location.
func (p *SexprParser) From() Point {
	return p.lexer.point
}

// To returns the parser's current location.
func (p *SexprParser) To() Point {
	return p.lexer.point
}

// SetFrom does nothing on parser.
func (p *SexprParser) SetFrom(point Point) {
}

// SetTo does nothing on parser.
func (p *SexprParser) SetTo(point Point) {
}

// Errorf implements Locator.Errorf.
func (p *SexprParser) Errorf(format string, a ...interface{}) error {
	result := NewErrorf(format, a...)
	from := p.From()
	result.SetLocation(from.Source, from.Line, from.Col)
	return result
}

// Warningf implements Locator.Warningf.
func (p *SexprParser) Warningf(format string, a ...interface{}) {
	msg := fmt.Sprintf(format, a...)
	fmt.Printf("%s: warning: %s", p.From(), msg)
}

// Infof implements Locator.Infof.
func (p *SexprParser) Infof(format string, a ...interface{}) {
	msg := fmt.Sprintf(format, a...)
	fmt.Printf("%s: %s", p.From(), msg)
}

// Next parses the next value.
func (p *SexprParser) Next() (Value, error) {
	for {
		v, err := p.parseNext()
		if err != nil {
			return nil, err
		}
		v, err = p.Filter(v)
		if err == ErrSexprNext {
			continue
		}
		return v, err
	}
}

func (p *SexprParser) parseNext() (Value, error) {
	t, err := p.lexer.Get()
	if err != nil {
		return nil, err
	}
	switch t.Type {
	case '\'', '`', ',', TCommaAt:
		v, err := p.Next()
		if err != nil {
			if errors.Is(err, io.EOF) {
				return nil, p.lexer.errf("unexpected EOF")
			}
			return nil, err
		}

		var next Value
		locator, ok := v.(Locator)
		if ok {
			next = NewLocationPair(locator.From(), locator.To(), v, nil)
		} else {
			next = NewLocationPair(p.lexer.tokenStart, p.lexer.point, v, nil)
		}

		var kw Value
		switch t.Type {
		case '\'':
			kw = NewSymbol("quote")
		case '`':
			kw = NewSymbol("quasiquote")
		case ',':
			kw = NewSymbol("unquote")
		case TCommaAt:
			kw = NewSymbol("unquote-splicing")
		default:
			panic("unknown keyword")
		}

		return NewLocationPair(t.From, t.To, kw, next), nil

	case '(', '[':
		var list, cursor Pair
		start := t.Type

		for {
			t, err = p.lexer.Get()
			if err != nil {
				if errors.Is(err, io.EOF) {
					if p.InfiniteRPar {
						p.MissingRPar++
						t = &Token{
							Type: ')',
						}
					} else {
						return nil, p.lexer.errf("unexpected EOF")
					}
				} else {
					return nil, err
				}
			}
			if t.Type == ')' {
				if start == '[' {
					return nil, t.Errorf("unexpected token: %v, expected: ]", t)
				}
				return list, nil
			} else if t.Type == ']' {
				if start == '(' {
					return nil, t.Errorf("unexpected token: %v, expected: )", t)
				}
				return list, nil
			} else if t.Type == '.' {
				if cursor == nil {
					return nil, t.Errorf("unexpected token: %v", t)
				}
				t, err = p.lexer.Get()
				if err != nil {
					if errors.Is(err, io.EOF) {
						return nil, p.lexer.errf("unexpected EOF")
					}
					return nil, err
				}
				p.lexer.Unget(t)

				v, err := p.Next()
				if err != nil {
					if errors.Is(err, io.EOF) {
						return nil, p.lexer.errf("unexpected EOF")
					}
					return nil, err
				}
				cursor.SetCdr(v)
				cursor.SetTo(t.From)

				t, err = p.lexer.Get()
				if err != nil {
					if errors.Is(err, io.EOF) {
						return nil, p.lexer.errf("unexpected EOF")
					}
					return nil, err
				}
				if t.Type != ')' {
					return nil, t.Errorf("unexpected input %v, expected: )", t)
				}
				return list, nil
			}
			p.lexer.Unget(t)

			v, err := p.Next()
			if err != nil {
				if errors.Is(err, io.EOF) {
					return nil, p.lexer.errf("unexpected EOF")
				}
				return nil, err
			}

			if cursor == nil {
				cursor = NewLocationPair(t.From, t.To, v, nil)
				list = cursor
			} else {
				cdr := NewLocationPair(t.From, t.To, v, nil)
				cursor.SetCdr(cdr)
				cursor = cdr
			}
		}

	case THashLPar:
		var elements []Value
		for {
			t, err = p.lexer.Get()
			if err != nil {
				if errors.Is(err, io.EOF) {
					return nil, p.lexer.errf("unexpected EOF")
				}
				return nil, err
			}
			if t.Type == ')' {
				return Vector(elements), nil
			}
			p.lexer.Unget(t)

			v, err := p.Next()
			if err != nil {
				if errors.Is(err, io.EOF) {
					return nil, p.lexer.errf("unexpected EOF")
				}
				return nil, err
			}
			v, _ = Unbox(v)
			elements = append(elements, v)
		}

	case TVU8LPar:
		var elements []byte
		for {
			t, err = p.lexer.Get()
			if err != nil {
				if errors.Is(err, io.EOF) {
					return nil, p.lexer.errf("unexpected EOF")
				}
				return nil, err
			}
			switch t.Type {
			case ')':
				return Bytevector(elements), nil

			case TNumber:
				v, err := Int64(t.Number)
				if err != nil || v < 0 || v > 0xff {
					return nil, t.Errorf("invalid bytevector initializer: '%v'",
						v)
				}
				elements = append(elements, byte(v))

			default:
				return nil, t.Errorf("invalid bytevector initializer: '%v'", t)
			}
		}

	case TIdentifier:
		var comment string
		switch t.Identifier {
		case "define", "define-constant", "define-syntax":
			comment = strings.Join(p.lexer.Comment(t.From), "\n")
		}
		return &Symbol{
			Name:    t.Identifier,
			Point:   t.From,
			Comment: comment,
		}, nil

	case TBoolean:
		return Boolean(t.Bool), nil

	case TNumber:
		return NewNumber(t.Number, t.NumberType), nil

	case TCharacter:
		return Character(t.Char), nil

	case TString:
		return String([]byte(t.Str)), nil

	default:
		return nil, t.Errorf("unexpected token: %v", t)
	}
}

// ParseSexpr parses the s-expression.
func ParseSexpr(sexpr string) (Value, error) {
	parser := NewSexprParser("input", strings.NewReader(sexpr))
	return parser.Next()
}

// MustParseSexpr parses the s-expression. The function panics if the
// input sexpr is not a valid s-expression.
func MustParseSexpr(sexpr string) Value {
	v, err := ParseSexpr(sexpr)
	if err != nil {
		panic(`sexpr: ParseSexpr(` + quote(sexpr) + `): ` + err.Error())
	}
	return v
}

func quote(s string) string {
	if strconv.CanBackquote(s) {
		return "`" + s + "`"
	}
	return strconv.Quote(s)
}
