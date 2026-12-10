package aoc

import "core:bufio"
import "core:fmt"
import "core:io"
import "core:os"
import "core:strings"

print_solution :: proc(part, expected, actual: int) {
	fmt.printf("Part %d:\n  Expected: %d\n  Actual:   %d\n  Equal:    %t\n", part, expected, actual, expected == actual)
}

Buffered_File_Reader :: struct {
	reader: bufio.Reader,
	file: ^os.File,
	buffer: [4096]byte,
}

buffered_file_reader_init :: proc(filepath: string, bfr: ^Buffered_File_Reader) -> os.Error {
	bfr.file = os.open(filepath) or_return
	bufio.reader_init_with_buf(&bfr.reader, os.to_stream(bfr.file), bfr.buffer[:])
	return nil
}

buffered_file_reader_destroy :: proc(bfr: ^Buffered_File_Reader) {
	if bfr.file != nil {
		bufio.reader_destroy(&bfr.reader)
		os.close(bfr.file)
		bfr.file = nil
	}
}

Line_Result :: union {
	[]byte,
	os.Error,
}

read_line :: proc(reader: ^bufio.Reader) -> (Line_Result, bool) {
	bytes, err := bufio.reader_read_slice(reader, '\n')

	if err != nil && err != io.Error.EOF {
		return os.Error(err), false
	}

	line := strings.trim_right(string(bytes), "\r\n")
	return transmute([]byte)line, err != .EOF
}
