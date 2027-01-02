//
// Copyright (c) 2023-2026 Markku Rossi
//
// All rights reserved.
//
// The (rnrs files (6)) library.
//

package scheme

import (
	"errors"
	"fmt"
	"io/fs"
	"os"

	"github.com/markkurossi/scheme/types"
)

// 9. File system - (rnrs files (6))
var rnrsFilesBuiltins = []Builtin{
	{
		Name:   "file-exists?",
		Args:   []string{"filename<string>"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			filename, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[0])
			}
			_, err := scm.Params.FS.Stat(string(filename))
			return Boolean(!errors.Is(err, os.ErrNotExist)), nil
		},
	},
	{
		Name:   "file-directory?",
		Args:   []string{"filename<string>"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			filename, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[0])
			}
			info, err := scm.Params.FS.Lstat(string(filename))
			if err != nil {
				return nil, err
			}
			return Boolean(info.IsDir()), nil
		},
	},
	{
		Name:   "file-regular?",
		Args:   []string{"filename<string>"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			filename, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[0])
			}
			info, err := scm.Params.FS.Lstat(string(filename))
			if err != nil {
				return nil, err
			}
			return Boolean(info.Mode()&fs.ModeType == 0), nil
		},
	},
	{
		Name:   "file-symbolic-link?",
		Args:   []string{"filename<string>"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			filename, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[0])
			}
			info, err := scm.Params.FS.Lstat(string(filename))
			if err != nil {
				return nil, err
			}
			return Boolean(info.Mode()&fs.ModeSymlink != 0), nil
		},
	},
	{
		Name:   "delete-file",
		Args:   []string{"filename<string>"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			filename, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[0])
			}
			err := scm.Params.FS.Remove(string(filename))
			if err != nil {
				return nil, err
			}
			return Boolean(true), nil
		},
	},

	{
		Name:   "current-directory",
		Args:   []string{"[path<string>]"},
		Return: types.String,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			if len(args) == 1 {
				d, ok := args[0].(String)
				if !ok {
					return nil, fmt.Errorf("invalid directory: %v", args[0])
				}
				err := scm.Params.FS.Chdir(string(d))
				if err != nil {
					return nil, err
				}
				return d, nil
			}
			d, err := scm.Params.FS.Getwd()
			if err != nil {
				return nil, err
			}
			return String(d), nil
		},
	},
	{
		Name:   "mkdir",
		Args:   []string{"path<string>", "[mode<int>]"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			path, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid directory: %v", args[0])
			}
			var mode uint32 = 0750
			if len(args) == 2 {
				switch m := args[1].(type) {
				case Int:
					mode = uint32(m)
				case *BigInt:
					mode = uint32(m.I.Int64())
				default:
					return nil, fmt.Errorf("invalid mode: %v", args[1])
				}
			}
			err := scm.Params.FS.Mkdir(string(path), os.FileMode(mode))
			if err != nil {
				return nil, err
			}
			return Boolean(true), nil
		},
	},
	{
		Name: "directory-list",
		Args: []string{"[path<string>]"},
		Return: &types.Type{
			Enum: types.EnumPair,
			Car:  types.String,
			Cdr:  types.Any,
		},
		Native: func(scm *Scheme, args []Value) (Value, error) {
			var dir string
			var err error

			if len(args) == 0 {
				dir, err = scm.Params.FS.Getwd()
				if err != nil {
					return nil, err
				}
			} else {
				d, ok := args[0].(String)
				if !ok {
					return nil, fmt.Errorf("invalid path: %v", args[0])
				}
				dir = string(d)
			}

			entries, err := scm.Params.FS.ReadDir(dir)
			if err != nil {
				return nil, err
			}

			var result Pair
			for i := len(entries) - 1; i >= 0; i-- {
				result = NewPair(String(entries[i].Name()), result)
			}

			return result, nil
		},
	},
}
