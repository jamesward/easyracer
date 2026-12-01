Use Go 1.26 and conc for structured concurrency (the Go module `github.com/sourcegraph/conc` at `v0.3.0`), with the
standard library's `net/http` client for HTTP. Write a Go module (`go mod init`), add the dependency with
`go get github.com/sourcegraph/conc@v0.3.0`, and build it with `go build`; no other build tool.
