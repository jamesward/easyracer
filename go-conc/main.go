package main

import (
	"context"
	"errors"
	"fmt"
	"github.com/google/uuid"
	"github.com/jamesward/easyracer/go-conc/internal/conc"
	sourcegraphconc "github.com/sourcegraph/conc"
	"github.com/sourcegraph/conc/pool"
	"github.com/struCoder/pidusage"
	"io"
	"net/http"
	"os"
	"strconv"
	"strings"
	"syscall"
	"time"
)

func httpText(url string, ctx context.Context) (string, error) {
	req, newReqErr := http.NewRequestWithContext(ctx, "GET", url, nil)
	if newReqErr != nil {
		return "", newReqErr
	}

	resp, reqErr := http.DefaultClient.Do(req)
	if reqErr != nil {
		return "", reqErr
	}

	if resp.StatusCode < 200 || resp.StatusCode >= 300 {
		return "", errors.New("non-2xx HTTP response")
	}

	defer resp.Body.Close()
	body, readErr := io.ReadAll(resp.Body)
	if readErr != nil {
		return "", readErr
	}

	return string(body), nil
}

// Note that code is intentionally NOT shared across different scenarios

func scenario1(scenarioURL func(int) string) string {
	url := scenarioURL(1)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		httpTextToChannel := func() {
			text, err := httpText(url, ctx)
			if err == nil {
				result <- text
			}
		}

		wg.Go(httpTextToChannel)
		wg.Go(httpTextToChannel)

		return <-result
	})
}

func scenario2(scenarioURL func(int) string) string {
	url := scenarioURL(2)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		httpTextToChannel := func() {
			text, err := httpText(url, ctx)
			if err == nil {
				result <- text
			}
		}

		wg.Go(httpTextToChannel)
		wg.Go(httpTextToChannel)

		return <-result
	})
}

func scenario3(scenarioURL func(int) string) string {
	url := scenarioURL(3)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()

		for i := 1; i <= 10_000; i++ {
			// On certain (macOS?) machines, creating 100+ concurrent connections at a time
			// chs in connections being dropped due to "Connection reset by peer" error.
			//
			// If you are running on suresult a machine, uncomment the following line:
			//time.Sleep(500 * time.Microsecond)
			wg.Go(func() {
				text, err := httpText(url, ctx)
				if err != nil {
					// Connection reset by peer, occurs when connections are created too quickly
					syscallErr := &os.SyscallError{}
					isSyscallErr := errors.As(err, &syscallErr)
					if isSyscallErr && syscallErr.Syscall == "read" && syscallErr.Err == syscall.Errno(0x36) {
						panic(err)
					}

					return
				}

				result <- text
			})
		}

		return <-result
	})
}

func scenario4(scenarioURL func(int) string) string {
	url := scenarioURL(4)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		timeoutCtx, timeoutCancel := context.WithTimeout(context.Background(), 1*time.Second)
		defer timeoutCancel()
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		httpTextToChannel := func(ctx context.Context) func() {
			return func() {
				text, err := httpText(url, ctx)
				if err == nil {
					result <- text
				}
			}
		}

		wg.Go(httpTextToChannel(timeoutCtx))
		wg.Go(httpTextToChannel(ctx))

		return <-result
	})
}

func scenario5(scenarioURL func(int) string) string {
	url := scenarioURL(5)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		httpTextToChannel := func() {
			text, err := httpText(url, ctx)
			if err == nil {
				result <- text
			}
		}

		wg.Go(httpTextToChannel)
		wg.Go(httpTextToChannel)

		return <-result
	})
}

func scenario6(scenarioURL func(int) string) string {
	url := scenarioURL(6)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		httpTextToChannel := func() {
			text, err := httpText(url, ctx)
			if err == nil {
				result <- text
			}
		}

		wg.Go(httpTextToChannel)
		wg.Go(httpTextToChannel)
		wg.Go(httpTextToChannel)

		return <-result
	})
}

func scenario7(scenarioURL func(int) string) string {
	url := scenarioURL(7)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		httpTextToChannel := func() {
			text, err := httpText(url, ctx)
			if err == nil {
				result <- text
			}
		}

		wg.Go(httpTextToChannel)
		wg.Go(func() {
			time.Sleep(3 * time.Second)
			httpTextToChannel()
		})

		return <-result
	})
}

func scenario8(scenarioURL func(int) string) string {
	url := scenarioURL(8)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		openUseAndCloseToChannel := func() {
			openURL := fmt.Sprintf("%s?open", url)
			resourceID, openErr := httpText(openURL, ctx)
			if openErr != nil {
				return
			}

			defer func() {
				closeURL := fmt.Sprintf("%s?close=%s", url, resourceID)
				_, _ = httpText(closeURL, ctx)
			}()

			useURL := fmt.Sprintf("%s?use=%s", url, resourceID)
			text, useErr := httpText(useURL, ctx)
			if useErr != nil {
				return
			}

			result <- text
		}

		wg.Go(openUseAndCloseToChannel)
		wg.Go(openUseAndCloseToChannel)

		return <-result
	})
}

func scenario9(scenarioURL func(int) string) string {
	url := scenarioURL(9)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		httpTextToChannel := func() {
			text, err := httpText(url, ctx)
			if err == nil {
				result <- text
			} else {
				result <- ""
			}
		}

		for i := 1; i <= 10; i++ {
			wg.Go(httpTextToChannel)
		}

		text := ""
		for i := 1; i <= 10; i++ {
			text += <-result
		}

		return text
	})
}

func scenario10(scenarioURL func(int) string) string {
	url := scenarioURL(10)
	id := uuid.New().String()

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		ctx, cancel := context.WithCancel(context.Background())

		// Blocking
		wg.Go(func() {
			if ctx != nil {
				for ctx.Err() == nil {
				}
			}
		})
		// Blocker
		wg.Go(func() {
			blockerURL := fmt.Sprintf("%s?%s", url, id)
			_, err := httpText(blockerURL, ctx)
			if err == nil {
				cancel()
			}
		})

		// Reporter
		var reporter func() (string, error)
		reporter = func() (string, error) {
			sysInfo, getStatErr := pidusage.GetStat(os.Getpid())
			if getStatErr != nil {
				return "", getStatErr
			}

			url := fmt.Sprintf("%s?%s=%.3f", url, id, sysInfo.CPU/100.0)

			req, newReqErr := http.NewRequest("GET", url, nil)
			if newReqErr != nil {
				return "", newReqErr
			}

			resp, reqErr := http.DefaultClient.Do(req)
			if reqErr != nil {
				return "", reqErr
			}

			if resp.StatusCode < 200 || resp.StatusCode >= 400 {
				return "", errors.New("non-2xx/3xx HTTP response")
			}

			if resp.StatusCode >= 300 {
				time.Sleep(1 * time.Second)
				return reporter()
			}

			defer resp.Body.Close()
			body, readErr := io.ReadAll(resp.Body)
			if readErr != nil {
				return "", readErr
			}

			return string(body), nil
		}

		result, err := reporter()
		if err != nil {
			return fmt.Sprintf("error in reporter: %v", err)
		}

		return result
	})
}

func scenario11(scenarioURL func(int) string) string {
	url := scenarioURL(11)

	return conc.RunWithWaitGroup(func(wg conc.WaitGroup) string {
		result := make(chan string)
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		httpTextToChannel := func() {
			text, err := httpText(url, ctx)
			if err == nil {
				result <- text
			}
		}
		innerGroup := func() {
			conc.RunWithWaitGroup(func(wg conc.WaitGroup) any {
				wg.Go(httpTextToChannel)
				wg.Go(httpTextToChannel)

				return nil
			})
		}

		wg.Go(innerGroup)
		wg.Go(httpTextToChannel)

		return <-result
	})
}

func scenario12(scenarioURL func(int) string) string {
	url := scenarioURL(12)
	id := uuid.New().String()

	// Racer 1: retries after the Retry-After delay; when it stops for any reason, its cleanup
	// releases, and it hasn't stopped until the release response arrives
	retrying := func(ctx context.Context) (string, error) {
		defer func() {
			// the racer's context is cancelled when it loses, so release with a context that isn't
			req, newReqErr := http.NewRequestWithContext(context.WithoutCancel(ctx), "GET", fmt.Sprintf("%s?release=%s", url, id), nil)
			if newReqErr != nil {
				return
			}
			resp, reqErr := http.DefaultClient.Do(req)
			if reqErr != nil {
				return
			}
			_, _ = io.Copy(io.Discard, resp.Body)
			_ = resp.Body.Close()
		}()

		for {
			req, newReqErr := http.NewRequestWithContext(ctx, "GET", fmt.Sprintf("%s?attempt=%s", url, id), nil)
			if newReqErr != nil {
				return "", newReqErr
			}
			resp, reqErr := http.DefaultClient.Do(req)
			if reqErr != nil {
				return "", reqErr
			}
			body, readErr := io.ReadAll(resp.Body)
			_ = resp.Body.Close()
			if readErr != nil {
				return "", readErr
			}

			if resp.StatusCode == http.StatusOK {
				return string(body), nil
			}
			seconds, parseErr := strconv.Atoi(resp.Header.Get("Retry-After"))
			if resp.StatusCode != http.StatusServiceUnavailable || parseErr != nil {
				return "", errors.New("invalid response")
			}

			// wait before retrying, unless the race is over (time.Sleep would not notice the cancellation)
			select {
			case <-ctx.Done():
				return "", ctx.Err()
			case <-time.After(time.Duration(seconds) * time.Second):
			}
		}
	}

	// Racer 2: a plain request
	plain := func(ctx context.Context) (string, error) {
		req, newReqErr := http.NewRequestWithContext(ctx, "GET", fmt.Sprintf("%s?%s", url, id), nil)
		if newReqErr != nil {
			return "", newReqErr
		}
		resp, reqErr := http.DefaultClient.Do(req)
		if reqErr != nil {
			return "", reqErr
		}
		defer resp.Body.Close()
		body, readErr := io.ReadAll(resp.Body)
		if readErr != nil {
			return "", readErr
		}
		if resp.StatusCode != http.StatusOK {
			return "", errors.New("non-200 HTTP response")
		}
		return string(body), nil
	}

	// the race: the first racer to succeed wins (its body is unused: the result comes from the after request),
	// then the loser is cancelled, and wg.Wait() waits until it, including its cleanup, has stopped
	func() {
		var wg sourcegraphconc.WaitGroup
		defer wg.Wait()
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		// buffered, so a racer never blocks sending its outcome
		outcomes := make(chan error, 2)
		for _, racer := range []func(context.Context) (string, error){retrying, plain} {
			wg.Go(func() {
				_, err := racer(ctx)
				outcomes <- err
			})
		}
		// stop at the first success, or when both racers have failed
		for range 2 {
			if <-outcomes == nil {
				break
			}
		}
	}()

	resp, reqErr := http.Get(fmt.Sprintf("%s?after=%s", url, id))
	if reqErr != nil {
		return reqErr.Error()
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	return string(body)
}

func scenario13(scenarioURL func(int) string) string {
	url := scenarioURL(13)
	id := uuid.New().String()

	request := func(ctx context.Context) error {
		req, newReqErr := http.NewRequestWithContext(ctx, "GET", fmt.Sprintf("%s?%s", url, id), nil)
		if newReqErr != nil {
			return newReqErr
		}
		resp, reqErr := http.DefaultClient.Do(req)
		if reqErr != nil {
			return reqErr
		}
		defer resp.Body.Close()
		if _, readErr := io.Copy(io.Discard, resp.Body); readErr != nil {
			return readErr
		}
		if resp.StatusCode != http.StatusOK {
			return errors.New("non-200 HTTP response")
		}
		return nil
	}

	// at most 10 goroutines, so at most 10 requests open at a time: Go blocks until one is free;
	// a failed request cancels the others
	p := pool.New().WithContext(context.Background()).WithCancelOnError().WithMaxGoroutines(10)
	for i := 0; i < 200; i++ {
		p.Go(request)
	}
	if err := p.Wait(); err != nil {
		return err.Error()
	}

	resp, reqErr := http.Get(fmt.Sprintf("%s?result=%s", url, id))
	if reqErr != nil {
		return reqErr.Error()
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	return string(body)
}

func scenario14(scenarioURL func(int) string) string {
	url := scenarioURL(14)
	id := uuid.New().String()

	// one attempt; the timeout cancels the request, which closes its connection
	attempt := func(ctx context.Context, item int) error {
		attemptCtx, attemptCancel := context.WithTimeout(ctx, 1*time.Second)
		defer attemptCancel()
		req, newReqErr := http.NewRequestWithContext(attemptCtx, "GET", fmt.Sprintf("%s?%s=%d", url, id, item), nil)
		if newReqErr != nil {
			return newReqErr
		}
		resp, reqErr := http.DefaultClient.Do(req)
		if reqErr != nil {
			return reqErr
		}
		defer resp.Body.Close()
		if _, readErr := io.Copy(io.Discard, resp.Body); readErr != nil {
			return readErr
		}
		if resp.StatusCode != http.StatusOK {
			return errors.New("non-200 HTTP response")
		}
		return nil
	}

	// at most 10 goroutines, each requesting one item until it gets a 200,
	// so at most 10 requests open at a time; a failed request cancels the others
	p := pool.New().WithContext(context.Background()).WithCancelOnError().WithMaxGoroutines(10)
	for item := 0; item < 100; item++ {
		p.Go(func(ctx context.Context) error {
			for {
				err := attempt(ctx, item)
				if err == nil || ctx.Err() != nil || !errors.Is(err, context.DeadlineExceeded) {
					return err
				}
				// timed out: request the item again
			}
		})
	}
	if err := p.Wait(); err != nil {
		return err.Error()
	}

	resp, reqErr := http.Get(fmt.Sprintf("%s?result=%s", url, id))
	if reqErr != nil {
		return reqErr.Error()
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	return string(body)
}

func scenario15(scenarioURL func(int) string) string {
	url := scenarioURL(15)
	id := uuid.New().String()

	request := func(ctx context.Context) error {
		req, newReqErr := http.NewRequestWithContext(ctx, "GET", fmt.Sprintf("%s?%s", url, id), nil)
		if newReqErr != nil {
			return newReqErr
		}
		resp, reqErr := http.DefaultClient.Do(req)
		if reqErr != nil {
			return reqErr
		}
		defer resp.Body.Close()
		if _, readErr := io.Copy(io.Discard, resp.Body); readErr != nil {
			return readErr
		}
		if resp.StatusCode != http.StatusOK {
			return errors.New("non-200 HTTP response")
		}
		return nil
	}

	// all 5 must succeed: the first failure cancels the pool's context, which cancels the other requests,
	// and Wait returns once they've all stopped
	p := pool.New().WithContext(context.Background()).WithCancelOnError()
	for i := 0; i < 5; i++ {
		p.Go(request)
	}
	// expected: one of the requests failed
	_ = p.Wait()

	resp, reqErr := http.Get(fmt.Sprintf("%s?result=%s", url, id))
	if reqErr != nil {
		return reqErr.Error()
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	return string(body)
}

var scenarios = []func(func(int) string) string{
	scenario1, scenario2, scenario3, scenario4, scenario5, scenario6, scenario7, scenario8, scenario9, scenario10, scenario11, scenario12,
	scenario13, scenario14, scenario15,
}

// With no arguments, runs all scenarios against http://localhost:8080
// With a scenario number and a base URL, runs that scenario and prints its result
func main() {
	baseURL := "http://localhost:8080"
	toRun := scenarios

	if len(os.Args) == 3 {
		num, err := strconv.Atoi(os.Args[1])
		if err != nil || num < 1 || num > len(scenarios) {
			fmt.Fprintf(os.Stderr, "usage: %s [<scenario 1-%d> <base url>]\n", os.Args[0], len(scenarios))
			os.Exit(2)
		}
		baseURL = strings.TrimSuffix(os.Args[2], "/")
		toRun = scenarios[num-1 : num]
	} else if len(os.Args) != 1 {
		fmt.Fprintf(os.Stderr, "usage: %s [<scenario 1-%d> <base url>]\n", os.Args[0], len(scenarios))
		os.Exit(2)
	}

	scenarioURL := func(scenario int) string {
		return fmt.Sprintf("%s/%d", baseURL, scenario)
	}
	for _, scenario := range toRun {
		fmt.Println(scenario(scenarioURL))
	}
}
