package main

import (
	"context"
	"errors"
	"fmt"
	"github.com/google/uuid"
	"github.com/struCoder/pidusage"
	"io"
	"net/http"
	"os"
	"strconv"
	"strings"
	"sync"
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
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	httpTextToChannel := func() {
		defer wg.Done()
		text, err := httpText(url, ctx)
		if err == nil {
			result <- text
		}
	}

	wg.Add(2)
	go httpTextToChannel()
	go httpTextToChannel()

	return <-result
}

func scenario2(scenarioURL func(int) string) string {
	url := scenarioURL(2)
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	httpTextToChannel := func() {
		defer wg.Done()
		text, err := httpText(url, ctx)
		if err == nil {
			result <- text
		}
	}

	wg.Add(2)
	go httpTextToChannel()
	go httpTextToChannel()

	return <-result
}

func scenario3(scenarioURL func(int) string) string {
	url := scenarioURL(3)
	result := make(chan string, 10_000)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	for i := 1; i <= 10_000; i++ {
		wg.Add(1)
		// On certain (macOS?) machines, creating 100+ concurrent connections at a time
		// results in connections being dropped due to "Connection reset by peer" error.
		//
		// If you are running on such a machine, uncomment the following line:
		//time.Sleep(500 * time.Microsecond)
		go func() {
			defer wg.Done()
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
		}()
	}

	return <-result
}

func scenario4(scenarioURL func(int) string) string {
	url := scenarioURL(4)
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	timeoutCtx, timeoutCancel := context.WithTimeout(context.Background(), 1*time.Second)
	defer timeoutCancel()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	httpTextToChannel := func(ctx context.Context) {
		defer wg.Done()
		text, err := httpText(url, ctx)
		if err == nil {
			result <- text
		}
	}

	wg.Add(2)
	go httpTextToChannel(timeoutCtx)
	go httpTextToChannel(ctx)

	return <-result
}

func scenario5(scenarioURL func(int) string) string {
	url := scenarioURL(5)
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	httpTextToChannel := func() {
		defer wg.Done()
		text, err := httpText(url, ctx)
		if err == nil {
			result <- text
		}
	}

	wg.Add(2)
	go httpTextToChannel()
	go httpTextToChannel()

	return <-result
}

func scenario6(scenarioURL func(int) string) string {
	url := scenarioURL(6)
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	httpTextToChannel := func() {
		defer wg.Done()
		text, err := httpText(url, ctx)
		if err == nil {
			result <- text
		}
	}

	wg.Add(3)
	go httpTextToChannel()
	go httpTextToChannel()
	go httpTextToChannel()

	return <-result
}

func scenario7(scenarioURL func(int) string) string {
	url := scenarioURL(7)
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	httpTextToChannel := func() {
		defer wg.Done()
		text, err := httpText(url, ctx)
		if err == nil {
			result <- text
		}
	}

	wg.Add(2)
	go httpTextToChannel()
	time.Sleep(3 * time.Second)
	go httpTextToChannel()

	return <-result
}

func scenario8(scenarioURL func(int) string) string {
	url := scenarioURL(8)
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	openUseAndCloseToChannel := func() {
		defer wg.Done()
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
	wg.Add(2)
	go openUseAndCloseToChannel()
	go openUseAndCloseToChannel()

	return <-result
}

func scenario9(scenarioURL func(int) string) string {
	url := scenarioURL(9)
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	httpTextToChannel := func() {
		defer wg.Done()
		text, err := httpText(url, ctx)
		if err == nil {
			result <- text
		}
	}

	for i := 1; i <= 10; i++ {
		wg.Add(1)
		go httpTextToChannel()
	}

	// the number of successful responses varies, so collect them until all requests are done
	go func() {
		wg.Wait()
		close(result)
	}()

	text := ""
	for part := range result {
		text += part
	}
	return text
}

func scenario10(scenarioURL func(int) string) string {
	url := scenarioURL(10)
	id := uuid.New().String()

	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	wg.Add(1)
	go func(ctx context.Context) {
		defer wg.Done()
		if ctx != nil {
			for ctx.Err() == nil {
			}
		}
	}(ctx)
	wg.Add(1)
	go func() {
		defer wg.Done()
		blockerURL := fmt.Sprintf("%s?%s", url, id)
		_, err := httpText(blockerURL, ctx)
		if err == nil {
			cancel()
		}
	}()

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
}

func scenario11(scenarioURL func(int) string) string {
	url := scenarioURL(11)
	result := make(chan string)
	var wg sync.WaitGroup
	defer wg.Wait()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	httpTextToChannel := func(wg *sync.WaitGroup) {
		defer wg.Done()
		text, err := httpText(url, ctx)
		if err == nil {
			result <- text
		}
	}
	innerGroup := func(wg *sync.WaitGroup) {
		defer wg.Done()
		var innerWg sync.WaitGroup
		defer innerWg.Wait()

		innerWg.Add(2)
		go httpTextToChannel(&innerWg)
		go httpTextToChannel(&innerWg)
	}

	wg.Add(2)
	go innerGroup(&wg)
	go httpTextToChannel(&wg)

	return <-result
}

func scenario12(scenarioURL func(int) string) string {
	url := scenarioURL(12)
	id := uuid.New().String()
	result := make(chan string, 2)
	var wg sync.WaitGroup
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	retrying := func() (string, error) {
		// cleanup: release, and wait for the response; the racer is cancelled when it loses,
		// so the release uses a context that isn't
		defer func() {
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

	plain := func() (string, error) {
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

	for _, racer := range []func() (string, error){retrying, plain} {
		wg.Add(1)
		go func() {
			defer wg.Done()
			text, err := racer()
			if err == nil {
				result <- text
			}
		}()
	}
	// if both racers fail, there's no winner
	go func() {
		wg.Wait()
		close(result)
	}()

	// the winner (unused: the result comes from the after request)
	<-result
	// cancel the loser, and wait until it, including its cleanup, has stopped
	cancel()
	wg.Wait()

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
	// a buffered channel as a semaphore: at most 10 requests open at a time
	permits := make(chan struct{}, 10)
	var wg sync.WaitGroup
	ctx, cancel := context.WithCancelCause(context.Background())
	defer cancel(nil)

	request := func() error {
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

	for i := 0; i < 200 && ctx.Err() == nil; i++ {
		// wait until fewer than 10 requests are open
		permits <- struct{}{}
		wg.Add(1)
		go func() {
			defer wg.Done()
			defer func() { <-permits }()
			if err := request(); err != nil {
				// a failed request stops the others
				cancel(err)
			}
		}()
	}
	wg.Wait()
	if err := context.Cause(ctx); err != nil {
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
	// a buffered channel as a semaphore: at most 10 requests open at a time
	permits := make(chan struct{}, 10)
	var wg sync.WaitGroup
	ctx, cancel := context.WithCancelCause(context.Background())
	defer cancel(nil)

	// one attempt, holding a permit; the timeout cancels the request, which closes its connection
	attempt := func(item int) error {
		permits <- struct{}{}
		defer func() { <-permits }()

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

	for item := 0; item < 100; item++ {
		wg.Add(1)
		go func() {
			defer wg.Done()
			for {
				err := attempt(item)
				if err == nil || ctx.Err() != nil {
					return
				}
				if !errors.Is(err, context.DeadlineExceeded) {
					// a failed request stops the others
					cancel(err)
					return
				}
				// timed out: request the item again
			}
		}()
	}
	wg.Wait()
	if err := context.Cause(ctx); err != nil {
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
	var wg sync.WaitGroup
	// the first failure cancels the context, with the failure as its cause, which cancels the other requests
	ctx, cancel := context.WithCancelCause(context.Background())
	defer cancel(nil)

	request := func() (string, error) {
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

	for i := 0; i < 5; i++ {
		wg.Add(1)
		go func() {
			defer wg.Done()
			if _, err := request(); err != nil {
				// only the first cause is kept
				cancel(err)
			}
		}()
	}
	// wait until all the requests have stopped
	wg.Wait()
	// expected: one of the requests failed (context.Cause(ctx) is the failure)

	resp, reqErr := http.Get(fmt.Sprintf("%s?result=%s", url, id))
	if reqErr != nil {
		return reqErr.Error()
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	return string(body)
}

var scenarios = []func(func(int) string) string{
	scenario1, scenario2, scenario3, scenario4, scenario5, scenario6, scenario7, scenario8, scenario9, scenario10, scenario11, scenario12, scenario13, scenario14, scenario15,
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
