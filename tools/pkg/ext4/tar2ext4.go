// SPDX-License-Identifier: Apache-2.0
// Adapted from github.com/microsoft/hcsshim (MIT License, Copyright Microsoft Corporation)

package ext4

import (
	"archive/tar"
	"bufio"
	"encoding/binary"
	"fmt"
	"io"
	"os"
	"path"
	"strings"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/ext4/compact"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/ext4/format"
)

type params struct {
	convertWhiteout  bool
	convertBackslash bool
	ext4opts         []compact.Option
}

// Option is the type for optional parameters to Convert.
type Option func(*params)

// ConvertWhiteout instructs the converter to convert OCI-style whiteouts
// (beginning with .wh.) to overlay-style whiteouts.
func ConvertWhiteout(p *params) {
	p.convertWhiteout = true
}

// ConvertBackslash instructs the converter to replace `\` in path names with `/`.
// This is useful if the tar file was created on Windows, where `\` is the filepath separator.
func ConvertBackslash(p *params) {
	p.convertBackslash = true
}

// InlineData instructs the converter to write small files into the inode
// structures directly. This creates smaller images but currently is not
// compatible with DAX.
func InlineData(p *params) {
	p.ext4opts = append(p.ext4opts, compact.InlineData)
}

// MaximumDiskSize instructs the writer to limit the disk size to the specified
// value. This also reserves enough metadata space for the specified disk size.
// If not provided, then 16GB is the default.
func MaximumDiskSize(size int64) Option {
	return func(p *params) {
		p.ext4opts = append(p.ext4opts, compact.MaximumDiskSize(size))
	}
}

const (
	whiteoutPrefix = ".wh."
	opaqueWhiteout = ".wh..wh..opq"
)

// ConvertTarToExt4 writes a compact ext4 file system image that contains the files in the
// input tar stream.
func ConvertTarToExt4(r io.Reader, w io.ReadWriteSeeker, options ...Option) error {
	var p params
	for _, opt := range options {
		opt(&p)
	}

	t := tar.NewReader(bufio.NewReader(r))
	fs := compact.NewWriter(w, p.ext4opts...)
	for {
		hdr, err := t.Next()
		if err == io.EOF {
			break
		}
		if err != nil {
			return err
		}
		if err := p.addEntry(fs, hdr, t); err != nil {
			return err
		}
	}
	return fs.Close()
}

// addEntry adds one tar entry, with its content in body, to the file system.
func (p *params) addEntry(fs *compact.Writer, hdr *tar.Header, body io.Reader) error {
	name := hdr.Name
	linkName := hdr.Linkname
	if p.convertBackslash {
		// compactext assumes all paths are `/` separated
		// unconditionally replace all instances of `\`, regardless of GOOS
		name = strings.ReplaceAll(name, `\`, "/")
		linkName = strings.ReplaceAll(linkName, `\`, "/")
	}

	if err := fs.MakeParents(name); err != nil {
		return fmt.Errorf("failed to ensure parent directories for %s: %w", name, err)
	}

	if p.convertWhiteout {
		if dir, file := path.Split(name); strings.HasPrefix(file, whiteoutPrefix) {
			return addWhiteout(fs, dir, file)
		}
	}

	if hdr.Typeflag == tar.TypeLink {
		return fs.Link(linkName, name)
	}
	if err := fs.Create(name, fileFromHeader(hdr, linkName)); err != nil {
		return err
	}
	_, err := io.Copy(fs, body)
	return err
}

func addWhiteout(fs *compact.Writer, dir, file string) error {
	if file == opaqueWhiteout {
		// Update the directory with the appropriate xattr.
		f, err := fs.Stat(dir)
		if err != nil {
			return fmt.Errorf("failed to stat parent directory of whiteout %s: %w", file, err)
		}
		f.Xattrs["trusted.overlay.opaque"] = []byte("y")
		if err := fs.Create(dir, f); err != nil {
			return fmt.Errorf("failed to create opaque dir %s: %w", file, err)
		}
		return nil
	}
	// Create an overlay-style whiteout.
	f := &compact.File{
		Mode:     compact.S_IFCHR,
		Devmajor: 0,
		Devminor: 0,
	}
	if err := fs.Create(path.Join(dir, file[len(whiteoutPrefix):]), f); err != nil {
		return fmt.Errorf("failed to create whiteout file for %s: %w", file, err)
	}
	return nil
}

// tarModes is the file type of each tar entry type; other types get none.
var tarModes = map[byte]uint16{
	tar.TypeReg:     compact.S_IFREG,
	tar.TypeSymlink: compact.S_IFLNK,
	tar.TypeChar:    compact.S_IFCHR,
	tar.TypeBlock:   compact.S_IFBLK,
	tar.TypeDir:     compact.S_IFDIR,
	tar.TypeFifo:    compact.S_IFIFO,
}

func fileFromHeader(hdr *tar.Header, linkName string) *compact.File {
	f := &compact.File{
		Mode:     uint16(hdr.Mode),
		Atime:    hdr.AccessTime,
		Mtime:    hdr.ModTime,
		Ctime:    hdr.ChangeTime,
		Crtime:   hdr.ModTime,
		Size:     hdr.Size,
		Uid:      uint32(hdr.Uid),
		Gid:      uint32(hdr.Gid),
		Linkname: linkName,
		Devmajor: uint32(hdr.Devmajor),
		Devminor: uint32(hdr.Devminor),
		Xattrs:   make(map[string][]byte),
	}
	for key, value := range hdr.PAXRecords {
		const xattrPrefix = "SCHILY.xattr."
		if strings.HasPrefix(key, xattrPrefix) {
			f.Xattrs[key[len(xattrPrefix):]] = []byte(value)
		}
	}
	f.Mode &= ^compact.TypeMask
	f.Mode |= tarModes[hdr.Typeflag]
	return f
}

// Convert wraps ConvertTarToExt4 to produce an ext4 file system image from a tar stream.
func Convert(r io.Reader, w io.ReadWriteSeeker, options ...Option) error {
	return ConvertTarToExt4(r, w, options...)
}

// ReadExt4SuperBlock reads and returns ext4 super block from given device.
func ReadExt4SuperBlock(devicePath string) (*format.SuperBlock, error) {
	dev, err := os.OpenFile(devicePath, os.O_RDONLY, 0)
	if err != nil {
		return nil, err
	}
	defer dev.Close()

	return ReadExt4SuperBlockReadSeeker(dev)
}

// ReadExt4SuperBlockReadSeeker reads and returns ext4 super block given
// an io.ReadSeeker.
//
// The layout on disk is as follows:
// | Group 0 padding     | - 1024 bytes
// | ext4 SuperBlock     | - 1 block
// | Group Descriptors   | - many blocks
// | Reserved GDT Blocks | - many blocks
// | Data Block Bitmap   | - 1 block
// | inode Bitmap        | - 1 block
// | inode Table         | - many blocks
// | Data Blocks         | - many blocks
//
// More details can be found here https://ext4.wiki.kernel.org/index.php/Ext4_Disk_Layout
//
// Our goal is to skip the Group 0 padding, read and return the ext4 SuperBlock
func ReadExt4SuperBlockReadSeeker(rsc io.ReadSeeker) (*format.SuperBlock, error) {
	// save current reader position
	currBytePos, err := rsc.Seek(0, io.SeekCurrent)
	if err != nil {
		return nil, err
	}

	if _, err := rsc.Seek(1024, io.SeekCurrent); err != nil {
		return nil, err
	}
	var sb format.SuperBlock
	if err := binary.Read(rsc, binary.LittleEndian, &sb); err != nil {
		return nil, err
	}

	// reset the reader to initial position
	if _, err := rsc.Seek(currBytePos, io.SeekStart); err != nil {
		return nil, err
	}

	if sb.Magic != format.SuperBlockMagic {
		return nil, fmt.Errorf("not an ext4 file system")
	}
	return &sb, nil
}

// Ext4FileSystemSize reads ext4 superblock and returns the size of the underlying
// ext4 file system and its block size.
func Ext4FileSystemSize(r io.ReadSeeker) (int64, int, error) {
	sb, err := ReadExt4SuperBlockReadSeeker(r)
	if err != nil {
		return 0, 0, fmt.Errorf("failed to read ext4 superblock: %w", err)
	}
	blockSize := 1024 * (1 << sb.LogBlockSize)
	fsSize := int64(blockSize) * int64(sb.BlocksCountLow)
	return fsSize, blockSize, nil
}
