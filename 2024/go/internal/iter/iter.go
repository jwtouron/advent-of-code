package iter

import (
	"bufio"
	"iter"
	"os"
)

type FileLineIter struct {
	path string
	err error
}

func NewFileLineIter(path string) FileLineIter {
	return FileLineIter{path: path}
}

func (iter *FileLineIter) Err() error {
	return iter.err
}

func (iter *FileLineIter) Run() iter.Seq[string] {
	return func(yield func(string) bool) {
		var file *os.File
		file, iter.err = os.Open(iter.path)
		if iter.err != nil {
			return
		}

		defer file.Close()

		scanner := bufio.NewScanner(file)
		for scanner.Scan() {
			if !yield(scanner.Text()) {
				return
			}
		}

		iter.err = scanner.Err()
	}
}
