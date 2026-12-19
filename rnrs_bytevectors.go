//
// Copyright (c) 2023-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"bytes"
	"fmt"
	"strings"

	"github.com/markkurossi/scheme/types"
)

// Bytevector implements bytevector values.
type Bytevector []byte

// Scheme returns the value as a Scheme string.
func (v Bytevector) Scheme() string {
	return v.String()
}

// Eq tests if the argument value is eq? to this value.
func (v Bytevector) Eq(o Value) bool {
	ov, ok := o.(Bytevector)
	if !ok {
		return false
	}
	if len(v) == 0 && len(ov) == 0 {
		return true
	}
	return false
}

// Equal tests if the argument value is equal to this value.
func (v Bytevector) Equal(o Value) bool {
	ov, ok := o.(Bytevector)
	if !ok || len(v) != len(ov) {
		return false
	}
	for idx, vv := range v {
		if vv != ov[idx] {
			return false
		}
	}
	return true
}

// Type implements Value.Type.
func (v Bytevector) Type() *types.Type {
	return types.Bytevector
}

// Unbox implements Value.Unbox.
func (v Bytevector) Unbox() (Value, *types.Type) {
	return v, v.Type()
}

func (v Bytevector) String() string {
	var str strings.Builder
	str.WriteString("#vu8(")

	for idx, el := range v {
		if idx > 0 {
			str.WriteRune(' ')
		}
		str.WriteString(fmt.Sprintf("%d", el))
	}
	str.WriteRune(')')
	return str.String()
}

// 2. ytevectors - (rnrs bytevectors (6))
var rnrsBytevectorBuiltins = []Builtin{
	// 2.2. General operations.
	// XXX (endianness ⟨endianness symbol⟩)
	// XXX (native-endianness)
	{
		Name:   "bytevector?",
		Args:   []string{"obj"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			_, ok := args[0].(Bytevector)
			return Boolean(ok), nil
		},
	},
	{
		Name:   "make-bytevector",
		Args:   []string{"k", "[fill<int>]"},
		Return: types.Bytevector,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			length, err := Int64(args[0])
			if err != nil || length < 0 {
				return nil, fmt.Errorf("negative length: %v", args[0])
			}

			var fill byte
			if len(args) == 2 {
				f, err := Int64(args[1])
				if err != nil || f < -128 || f > 255 {
					return nil, fmt.Errorf("invalid fill: %v", args[1])
				}
				fill = byte(f)
			}
			elements := make([]byte, length)
			for i := 0; i < int(length); i++ {
				elements[i] = fill
			}

			return Bytevector(elements), nil
		},
	},
	{
		Name:   "bytevector-length",
		Args:   []string{"bytevector"},
		Return: types.InexactInteger,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			v, ok := args[0].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("not a bytevector: %v", args[0])
			}
			return MakeNumber(len(v)), nil
		},
	},
	{
		Name:   "bytevector=?",
		Args:   []string{"bytevector1", "bytevector2"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			v1, ok := args[0].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("not a bytevector: %v", args[0])
			}
			v2, ok := args[1].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("not a bytevector: %v", args[1])
			}
			return Boolean(bytes.Equal(v1, v2)), nil
		},
	},
	{
		Name:   "bytevector-fill!",
		Args:   []string{"bytevector", "fill<int>"},
		Return: types.Bytevector,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			v, ok := args[0].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("invalid bytevector: %v", args[0])
			}
			f, err := Int64(args[1])
			if err != nil || f < -128 || f > 255 {
				return nil, fmt.Errorf("invalid fill: %v", args[1])
			}
			fill := byte(f)

			for i := 0; i < len(v); i++ {
				v[i] = fill
			}

			return v, nil
		},
	},
	{
		Name: "bytevector-copy!",
		Args: []string{
			"source<bytevector>", "source-start<int>",
			"target<bytevector>", "target-start<int>", "k",
		},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			source, ok := args[0].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("invalid source: %v", args[0])
			}
			target, ok := args[2].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("invalid target: %v", args[2])
			}
			sourceStart, err := Int64(args[1])
			if err != nil || sourceStart < 0 {
				return nil, fmt.Errorf("invalid source-start: %v", args[1])
			}

			targetStart, err := Int64(args[3])
			if err != nil || targetStart < 0 {
				return nil, fmt.Errorf("invalid target-start: %v", args[3])
			}

			k, err := Int64(args[4])
			if err != nil || k < 0 {
				return nil, fmt.Errorf("invalid k: %v", args[4])
			}

			if sourceStart+k > int64(len(source)) {
				return nil, fmt.Errorf("invalid source range: %v+%v>%v",
					sourceStart, k, len(source))
			}
			if targetStart+k > int64(len(target)) {
				return nil, fmt.Errorf("invalid target range: %v+%v>%v",
					targetStart, k, len(target))
			}

			copy(target[targetStart:targetStart+k],
				source[sourceStart:sourceStart+k])

			return nil, nil
		},
	},
	{
		Name:   "bytevector-copy",
		Args:   []string{"bytevector"},
		Return: types.Bytevector,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			v, ok := args[0].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("not a bytevector: %v", args[0])
			}
			arr := make([]byte, len(v))
			copy(arr, v)

			return Bytevector(arr), nil
		},
	},
	{
		Name:   "bytevector-u8-ref",
		Args:   []string{"bytevector", "k"},
		Return: types.InexactInteger,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			v, ok := args[0].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("not a bytevector: %v", args[0])
			}
			k, err := Int64(args[1])
			if err != nil {
				return nil, fmt.Errorf("invalid index: %v", args[1])
			}
			if k < 0 || k >= int64(len(v)) {
				return nil, fmt.Errorf("invalid index: 0 <= %v < %v", k, len(v))
			}

			return MakeNumber(int(uint8(v[k]))), nil
		},
	},
	{
		Name:   "bytevector-s8-ref",
		Args:   []string{"bytevector", "k"},
		Return: types.InexactInteger,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			v, ok := args[0].(Bytevector)
			if !ok {
				return nil, fmt.Errorf("not a bytevector: %v", args[0])
			}
			k, err := Int64(args[1])
			if err != nil {
				return nil, fmt.Errorf("invalid index: %v", args[1])
			}
			if k < 0 || k >= int64(len(v)) {
				return nil, fmt.Errorf("invalid index: 0 <= %v < %v", k, len(v))
			}

			return MakeNumber(int(int8(v[k]))), nil
		},
	},
	// XXX bytevector-u8-set!
	// XXX bytevector-s8-set!
	// XXX bytevector->u8-list
	{
		Name:   "u8-list->bytevector",
		Args:   []string{"pair"},
		Return: types.Bytevector,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			var result Bytevector

			err := Map(func(idx int, v Value) error {
				b, err := Int64(v)
				if err != nil || b < 0 || b > 255 {
					return fmt.Errorf("invalid element %v: %v", idx, b)
				}
				result = append(result, byte(b))
				return nil
			}, args[0])
			if err != nil {
				return nil, err
			}
			return result, nil
		},
	},
	// XXX (bytevector-uint-ref bytevector k endianness size)
	// XXX (bytevector-sint-ref bytevector k endianness size)
	// XXX (bytevector-uint-set! bytevector k n endianness size)
	// XXX (bytevector-sint-set! bytevector k n endianness size)
	// XXX (bytevector->uint-list bytevector endianness size)
	// XXX (bytevector->sint-list bytevector endianness size)
	// XXX (uint-list->bytevector list endianness size)
	// XXX (sint-list->bytevector list endianness size)
	// XXX (bytevector-u16-ref bytevector k endianness)
	// XXX (bytevector-s16-ref bytevector k endianness)
	// XXX (bytevector-u16-native-ref bytevector k )
	// XXX (bytevector-s16-native-ref bytevector k )
	// XXX (bytevector-u16-set! bytevector k n endianness)
	// XXX (bytevector-s16-set! bytevector k n endianness)
	// XXX (bytevector-u16-native-set! bytevector k n)
	// XXX (bytevector-s16-native-set! bytevector k n)
	// XXX (bytevector-u32-ref bytevector k endianness)
	// XXX (bytevector-s32-ref bytevector k endianness)
	// XXX (bytevector-u32-native-ref bytevector k )
	// XXX (bytevector-s32-native-ref bytevector k )
	// XXX (bytevector-u32-set! bytevector k n endianness)
	// XXX (bytevector-s32-set! bytevector k n endianness)
	// XXX (bytevector-u32-native-set! bytevector k n)
	// XXX (bytevector-s32-native-set! bytevector k n)
	// XXX (bytevector-u64-ref bytevector k endianness)
	// XXX (bytevector-s64-ref bytevector k endianness)
	// XXX (bytevector-u64-native-ref bytevector k )
	// XXX (bytevector-s64-native-ref bytevector k )
	// XXX (bytevector-u64-set! bytevector k n endianness)
	// XXX (bytevector-s64-set! bytevector k n endianness)
	// XXX (bytevector-u64-native-set! bytevector k n)
	// XXX (bytevector-s64-native-set! bytevector k n)
	// XXX (bytevector-ieee-single-native-ref bytevector k )
	// XXX (bytevector-ieee-single-ref bytevector k endianness)
	// XXX (bytevector-ieee-double-native-ref bytevector k )
	// XXX (bytevector-ieee-double-ref bytevector k endianness)
	// XXX (bytevector-ieee-single-native-set! bytevector k x )
	// XXX (bytevector-ieee-single-set! bytevector k x endianness)
	// XXX (bytevector-ieee-double-native-set! bytevector k x )
	// XXX (bytevector-ieee-double-set! bytevector k x endianness)
	// XXX (string->utf8 string)
	// XXX (string->utf16 string)
	// XXX (string->utf16 string endianness)
	// XXX (string->utf32 string)
	// XXX (string->utf32 string endianness)
	// XXX (utf8->string bytevector)
	// XXX (utf16->string bytevector endianness)
	// XXX (utf16->string bytevector endianness endianness-mandatory)
	// XXX (utf32->string bytevector endianness)
	// XXX (utf32->string bytevector endianness endianness-mandatory)
}
