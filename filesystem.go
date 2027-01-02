//
// Copyright (c) 2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"fmt"
	iofs "io/fs"
	"math"
	"os"
	"path/filepath"
	"sort"
	"strings"
)

// FileSystem implements file system access using os.Root.
type FileSystem struct {
	wd     string
	mounts map[string]*FileMount
}

// FileMount specifies a file system mount with permissions and
// attributes.
type FileMount struct {
	root     *os.Root
	read     bool
	write    bool
	maxRead  int64
	maxWrite int64
}

// NewFileSystem creates a new file system with the current working
// dir wd.
func NewFileSystem(wd string) *FileSystem {
	return &FileSystem{
		wd:     wd,
		mounts: make(map[string]*FileMount),
	}
}

// NewFileMount creates a file system mount for root with the
// specified attributes. If maxRead or MaxWrite has value -1, the
// maximum operation size is not limited.
func NewFileMount(root *os.Root, read, write bool,
	maxRead, maxWrite int64) *FileMount {

	mount := &FileMount{
		root:  root,
		read:  read,
		write: write,
	}
	if maxRead < 0 {
		maxRead = math.MaxInt64
	}
	if maxWrite < 0 {
		maxWrite = math.MaxInt64
	}
	mount.maxRead = maxRead
	mount.maxWrite = maxWrite

	return mount
}

// Mount attaches mount to the root directory dir.
func (fs *FileSystem) Mount(dir string, mount *FileMount) error {
	_, ok := fs.mounts[dir]
	if ok {
		return fmt.Errorf("mount %v already exists", dir)
	}
	fs.mounts[dir] = mount
	return nil
}

// Open implements os.Open.
func (fs *FileSystem) Open(name string) (*os.File, error) {
	mount, path, err := fs.mount(name)
	if err != nil {
		return nil, err
	}
	if !mount.read {
		return nil, os.ErrPermission
	}
	return mount.root.Open(path)
}

// OpenFile implements os.OpenFile.
func (fs *FileSystem) OpenFile(name string, flag int, perm os.FileMode) (
	*os.File, error) {
	mount, path, err := fs.mount(name)
	if err != nil {
		return nil, err
	}
	accMask := flag & (os.O_RDONLY | os.O_WRONLY | os.O_RDWR)
	if accMask&os.O_RDWR != 0 && (!mount.read || !mount.write) {
		return nil, os.ErrPermission
	}
	if accMask&os.O_WRONLY != 0 && !mount.write {
		return nil, os.ErrPermission
	}
	if accMask&os.O_RDONLY != 0 && !mount.read {
		return nil, os.ErrPermission
	}
	if accMask == os.O_RDONLY && !mount.read {
		return nil, os.ErrPermission
	}
	return mount.root.OpenFile(path, flag, perm)
}

// Stat implements os.Stat.
func (fs *FileSystem) Stat(name string) (os.FileInfo, error) {
	mount, path, err := fs.mount(name)
	if err != nil {
		return nil, err
	}
	if !mount.read {
		return nil, os.ErrPermission
	}
	return mount.root.Stat(path)
}

// Lstat implements os.Lstat.
func (fs *FileSystem) Lstat(name string) (os.FileInfo, error) {
	mount, path, err := fs.mount(name)
	if err != nil {
		return nil, err
	}
	if !mount.read {
		return nil, os.ErrPermission
	}
	return mount.root.Lstat(path)
}

// Remove implements os.Remove.
func (fs *FileSystem) Remove(name string) error {
	mount, path, err := fs.mount(name)
	if err != nil {
		return err
	}
	if !mount.write {
		return os.ErrPermission
	}
	return mount.root.Remove(path)
}

// Chdir implements os.Chdir.
func (fs *FileSystem) Chdir(dir string) error {
	dir = filepath.Clean(dir)
	if !filepath.IsAbs(dir) {
		dir = filepath.Join(fs.wd, dir)
		dir = filepath.Clean(dir)
	}
	mount, path, err := fs.mount(dir)
	if err != nil {
		return err
	}
	if !mount.read {
		return os.ErrPermission
	}
	// Check that the mount path is a directory.
	info, err := mount.root.Lstat(path)
	if err != nil {
		return err
	}
	if !info.IsDir() {
		return iofs.ErrInvalid
	}
	fs.wd = dir

	return nil
}

// Getwd implements os.Getwd.
func (fs *FileSystem) Getwd() (string, error) {
	return fs.wd, nil
}

// Mkdir implements os.Mkdir.
func (fs *FileSystem) Mkdir(name string, perm os.FileMode) error {
	mount, path, err := fs.mount(name)
	if err != nil {
		return err
	}
	if !mount.write {
		return os.ErrPermission
	}
	return mount.root.Mkdir(path, perm)
}

// ReadDir implements os.ReadDir.
func (fs *FileSystem) ReadDir(name string) ([]os.DirEntry, error) {
	name = filepath.Clean(name)

	if name == "/" {
		// Do we have the "/" mount?
		_, ok := fs.mounts["/"]
		if !ok {
			return fs.readPseudoRoot()
		}
	}

	mount, path, err := fs.mount(name)
	if err != nil {
		return nil, err
	}
	if !mount.read {
		return nil, os.ErrPermission
	}
	mfs := mount.root.FS()
	rdfs, ok := mfs.(iofs.ReadDirFS)
	if !ok {
		return nil, fmt.Errorf("invalid root: %T", mfs)
	}

	return rdfs.ReadDir(path)
}

var (
	_ iofs.DirEntry = &pseudoDirEntry{}
)

type pseudoDirEntry struct {
	name string
	mode iofs.FileMode
	info iofs.FileInfo
}

func (pde pseudoDirEntry) Name() string {
	return pde.name
}

func (pde pseudoDirEntry) IsDir() bool {
	return true
}

func (pde pseudoDirEntry) Type() iofs.FileMode {
	return pde.mode
}

func (pde pseudoDirEntry) Info() (iofs.FileInfo, error) {
	return pde.info, nil
}

func (fs *FileSystem) readPseudoRoot() ([]os.DirEntry, error) {
	var entries []os.DirEntry

	for name, mount := range fs.mounts {
		info, err := mount.root.Stat(".")
		if err != nil {
			return nil, err
		}
		mode := info.Mode()
		if !mount.read {
			mode &^= 0555
		}
		if !mount.write {
			mode &^= 0222
		}
		entries = append(entries, pseudoDirEntry{
			name: name,
			mode: mode,
			info: info,
		})
	}

	sort.Slice(entries, func(i, j int) bool {
		return entries[i].Name() < entries[j].Name()
	})

	return entries, nil
}

func (fs *FileSystem) mount(path string) (*FileMount, string, error) {
	path = filepath.Clean(path)
	if filepath.IsAbs(path) {
		path = path[1:]
	} else {
		// Make absolute path.
		wd, err := fs.Getwd()
		if err != nil {
			return nil, "", err
		}
		if !filepath.IsAbs(wd) {
			return nil, "", fmt.Errorf("cwd is not absolute: %v", wd)
		}
		path = filepath.Join(wd[1:], path)
	}

	// Do we have the "/" mount?
	mount, ok := fs.mounts["/"]
	if ok {
		return mount, path, nil
	}

	// Find mount.

	sep := strings.IndexRune(path, filepath.Separator)

	var dir string
	if sep < 0 {
		dir = path
		path = ""
	} else {
		dir = path[:sep]
		path = path[sep+1:]
	}
	if len(path) == 0 {
		path = "."
	}

	mount, ok = fs.mounts[dir]
	if ok {
		return mount, path, nil
	}

	return nil, "", os.ErrNotExist
}
