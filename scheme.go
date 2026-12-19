//
// Copyright (c) 2022-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"bytes"
	"embed"
	"fmt"
	"io"
	"os"
	"path"
	"strings"

	"github.com/markkurossi/scheme/pp"
)

// runtime holds runtime functions defined in Scheme.
//
//go:embed runtime/*.scm
var runtime embed.FS

// Scheme implements Scheme interpreter and virtual machine.
type Scheme struct {
	Params  Params
	Stdin   *Port
	Stdout  *Port
	Stderr  *Port
	Parsing bool

	hasRuntime bool

	nextTypeVar    int
	interactionEnv *EvalEnv

	pc      int
	sp      int
	fp      int
	stack   []Value
	frameFL *Frame
}

// Params define the configuration parameters for Scheme.
type Params struct {
	// Permissions define the runtime permissions. As a default, no
	// permissions are defined i.e. only safe procedures can be
	// executed.
	Permissions Permissions

	// Verbosity level.
	Verbosity int

	// Quiet output.
	Quiet bool

	// NoRuntime specifies if the Scheme-implemented runtime is
	// initialized.
	NoRuntime bool

	// Do not warn when redefining global symbols.
	NoWarnDefine bool

	// Pragmas.
	Pragma  Pragmas
	pragmas []Pragmas
}

// Permissions define the runtime permissions.
type Permissions uint64

var permissionNames = []string{
	"fs-read",
	"fs-write",
}

func (p Permissions) String() string {
	var result string

	for idx, name := range permissionNames {
		if p&(1<<idx) != 0 {
			if len(result) > 0 {
				result += ","
			}
			result += name
		}
	}

	return result
}

// Runtime permissions.
const (
	PermFSRead Permissions = 1 << iota
	PermFSWrite

	PermAll Permissions = 0xffffffffffffffff
)

// Verbose returns true if verbose output is enabled.
func (p *Params) Verbose() bool {
	return p.Verbosity > 0
}

// Verbose2 returns true if verbosity is 2 or more.
func (p *Params) Verbose2() bool {
	return p.Verbosity >= 2
}

// PushScope push a new compilation scope and saves the current
// parameters.
func (p *Params) PushScope() {
	p.pragmas = append(p.pragmas, p.Pragma)
}

// PopScope pops a compilation scope and restores saved parameters.
func (p *Params) PopScope() {
	if len(p.pragmas) == 0 {
		panic("scope stack underflow")
	}
	p.Pragma = p.pragmas[len(p.pragmas)-1]
	p.pragmas = p.pragmas[:len(p.pragmas)-1]
}

// Pragmas define compilation pragmas.
type Pragmas struct {
	// Do not check boolean expressions in boolean contexts.
	NoCheckBooleanExprs bool

	// Enable verbose typechecks.
	VerboseTypecheck bool
}

// New creates a new Scheme interpreter.
func New() (*Scheme, error) {
	return NewWithParams(Params{})
}

// NewWithParams creates a new Scheme interpreter with the parameters.
func NewWithParams(params Params) (*Scheme, error) {
	scm := &Scheme{
		Params:         params,
		Stdin:          NewPort("stdin", os.Stdin),
		Stdout:         NewPort("stdout", os.Stdout),
		Stderr:         NewPort("stderr", os.Stderr),
		stack:          make([]Value, 4096), // XXX initial stack depth
		interactionEnv: NewEvalEnv(),
	}

	scm.interactionEnv.DefineBuiltins(booleanBuiltins)
	scm.interactionEnv.DefineBuiltins(characterBuiltins)
	scm.interactionEnv.DefineBuiltins(listBuiltins)
	scm.interactionEnv.DefineBuiltins(numberBuiltins)
	scm.interactionEnv.DefineBuiltins(procedureBuiltins)
	scm.interactionEnv.DefineBuiltins(stringBuiltins)
	scm.interactionEnv.DefineBuiltins(symbolBuiltins)
	scm.interactionEnv.DefineBuiltins(vectorBuiltins)
	scm.interactionEnv.DefineBuiltins(loadBuiltins)
	scm.interactionEnv.DefineBuiltins(vmBuiltins)

	scm.interactionEnv.DefineBuiltins(rnrsUnicodeBuiltins)
	scm.interactionEnv.DefineBuiltins(rnrsBytevectorBuiltins)
	scm.interactionEnv.DefineBuiltins(rnrsIOSimpleBuiltins)
	scm.interactionEnv.DefineBuiltins(rnrsIOPortsBuiltins)
	scm.interactionEnv.DefineBuiltins(rnrsFilesBuiltins)
	scm.interactionEnv.DefineBuiltins(rnrsMutablePairsBuiltins)
	scm.interactionEnv.DefineBuiltins(rnrsMutableStringsBuiltins)
	scm.interactionEnv.DefineBuiltins(rnrsProgramsBuiltins)
	scm.interactionEnv.DefineBuiltins(rnrsEvalBuiltins)

	scm.interactionEnv.DefineBuiltins(schemeDebugBuiltins)
	scm.interactionEnv.DefineBuiltins(schemeEvalBuiltins)
	scm.interactionEnv.DefineBuiltins(schemeIOSimpleBuiltins)

	scm.interactionEnv.DefineBuiltins(srfi28Builtins)
	scm.interactionEnv.DefineBuiltins(srfi98Builtins)

	if !scm.Params.NoRuntime {
		err := scm.loadRuntime("runtime")
		if err != nil {
			return nil, err
		}
	}

	return scm, nil
}

func (scm *Scheme) verbosef(format string, a ...interface{}) {
	if scm.Params.Verbose() {
		scm.Stdout.Printf(format, a...)
	}
}

const typeInferRuntime = true

func (scm *Scheme) loadRuntime(dir string) error {
	entries, err := runtime.ReadDir(dir)
	if err != nil {
		return err
	}
	scm.verbosef("runtime:\n")
	for idx, entry := range entries {
		name := entry.Name()
		if !strings.HasSuffix(name, ".scm") {
			continue
		}
		file := path.Join(dir, name)
		scm.verbosef("%6d : %v\n", idx, file)
		data, err := runtime.ReadFile(file)
		if err != nil {
			return err
		}
		_, err = scm.eval(file, bytes.NewReader(data), typeInferRuntime)
		if err != nil {
			return err
		}
	}
	scm.hasRuntime = true

	return nil
}

// InteractionEnv returns the scheme's interaction environment.
func (scm *Scheme) InteractionEnv() *EvalEnv {
	return scm.interactionEnv
}

// EvalFile evaluates the scheme file.
func (scm *Scheme) EvalFile(file string) (Value, error) {
	in, err := os.Open(file)
	if err != nil {
		return nil, err
	}
	defer in.Close()
	return scm.Eval(file, in)
}

// Eval evaluates the scheme source.
func (scm *Scheme) Eval(source string, in io.Reader) (Value, error) {
	if scm.hasRuntime {
		return scm.evalRuntime(source, in)
	}
	return scm.eval(source, in, true)
}

func (scm *Scheme) evalRuntime(source string, in io.Reader) (Value, error) {
	library, err := scm.Load(source, in)
	if err != nil {
		return nil, err
	}
	sym := scm.interactionEnv.Intern("scheme::init-library")

	return scm.Apply(sym.Global, []Value{library, Boolean(true)})
}

func (scm *Scheme) eval(source string, in io.Reader, typeInfer bool) (
	Value, error) {

	library, err := scm.Load(source, in)
	if err != nil {
		return nil, err
	}
	values, ok := ListValues(library)
	if !ok || len(values) != 5 {
		return nil, fmt.Errorf("invalid library: %v", library)
	}
	lib, ok := values[4].(*Library)
	if !ok {
		return nil, fmt.Errorf("invalid library: %T", values[4])
	}

	init, err := lib.Compile(typeInfer)
	if err != nil {
		return nil, err
	}

	return scm.Apply(init, nil)
}

// Vet checks the source for errors.
func (scm *Scheme) Vet(source string, in io.Reader) error {
	library, err := scm.Load(source, in)
	if err != nil {
		return err
	}
	sym := scm.interactionEnv.Intern("scheme::init-library")

	_, err = scm.Apply(sym.Global, []Value{library, Boolean(false)})
	if err != nil {
		return err
	}
	return err
}

// PrettyPrint formats the souce code into the pp.Writer.
func (scm *Scheme) PrettyPrint(source string, in io.Reader,
	w pp.Writer) error {

	library, err := scm.Load(source, in)
	if err != nil {
		return err
	}
	sym := scm.interactionEnv.Intern("scheme::init-library")

	_, err = scm.Apply(sym.Global, []Value{library, Boolean(false)})
	if err != nil {
		return err
	}
	values, ok := ListValues(library)
	if !ok || len(values) != 5 {
		return fmt.Errorf("invalid library: %v", library)
	}
	lib, ok := values[4].(*Library)
	if !ok {
		return fmt.Errorf("invalid library: %T", values[4])
	}
	return lib.PrettyPrint(w)
}

// Global returns the global value of the symbol.
func (scm *Scheme) Global(name string) (Value, error) {
	id, ok := scm.interactionEnv.symbols[name]
	if !ok || id.Flags&FlagDefined == 0 {
		return nil, fmt.Errorf("undefined symbol '%s'", name)
	}
	return id.Global, nil
}

// SetGlobal sets the value of the global symbol. The function returns
// an error if the symbols was defined to be a FlagFinal. The symbol
// will became defined if it was undefined before the call.
func (scm *Scheme) SetGlobal(name string, value Value) error {
	id := scm.interactionEnv.Intern(name)
	if id.Flags&FlagConst != 0 {
		return fmt.Errorf("can't reset final symbol '%s'", name)
	}
	id.Flags |= FlagDefined
	id.Global = value
	return nil
}
