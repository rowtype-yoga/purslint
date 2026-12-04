package ffi

import (
	"os"
	"os/exec"
	"strconv"
	"strings"
)

// ColumnsImpl runs `stty size` on the controlling terminal and returns its second number, the
// width. Any failure, such as no terminal or no stty on Windows, gives 0.
func ColumnsImpl() int {
	tty, err := os.Open("/dev/tty")
	if err != nil {
		return 0
	}
	defer tty.Close()
	command := exec.Command("stty", "size")
	command.Stdin = tty
	output, err := command.Output()
	if err != nil {
		return 0
	}
	fields := strings.Fields(string(output))
	if len(fields) != 2 {
		return 0
	}
	width, err := strconv.Atoi(fields[1])
	if err != nil {
		return 0
	}
	return width
}
