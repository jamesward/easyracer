package main

import (
	"bufio"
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
	result := make(chan string)
	var wg sync.WaitGroup
	ctx, cancel := context.WithCancel(context.Background())

	// when the event stream racer stops, it checks that it stopped promptly; the check's response is the scenario result
	var checked string
	check := func() {
		// the racer's context is cancelled when it loses, so check with a context that isn't
		req, newReqErr := http.NewRequestWithContext(context.WithoutCancel(ctx), "GET", fmt.Sprintf("%s?check=%s", url, id), nil)
		if newReqErr != nil {
			checked = newReqErr.Error()
			return
		}
		resp, reqErr := http.DefaultClient.Do(req)
		if reqErr != nil {
			checked = reqErr.Error()
			return
		}
		defer resp.Body.Close()
		body, _ := io.ReadAll(resp.Body)
		checked = string(body)
	}

	events := func() (string, error) {
		defer check()

		lastEventID := ""
		retry := 3 * time.Second
		for {
			req, newReqErr := http.NewRequestWithContext(ctx, "GET", fmt.Sprintf("%s?events=%s", url, id), nil)
			if newReqErr != nil {
				return "", newReqErr
			}
			req.Header.Set("Accept", "text/event-stream")
			if lastEventID != "" {
				req.Header.Set("Last-Event-ID", lastEventID)
			}

			resp, reqErr := http.DefaultClient.Do(req)
			if reqErr != nil {
				return "", reqErr
			}
			if resp.StatusCode != http.StatusOK {
				_ = resp.Body.Close()
				return "", errors.New("non-200 HTTP response")
			}

			data := ""
			scanner := bufio.NewScanner(resp.Body)
			for scanner.Scan() {
				line := scanner.Text()
				switch {
				case line == "":
					if data == "right" {
						_ = resp.Body.Close()
						return data, nil
					}
					data = ""
				case strings.HasPrefix(line, "id:"):
					lastEventID = strings.TrimSpace(line[len("id:"):])
				case strings.HasPrefix(line, "data:"):
					data += strings.TrimSpace(line[len("data:"):])
				case strings.HasPrefix(line, "retry:"):
					if ms, err := strconv.Atoi(strings.TrimSpace(line[len("retry:"):])); err == nil {
						retry = time.Duration(ms) * time.Millisecond
					}
				}
			}
			_ = resp.Body.Close()
			if scanErr := scanner.Err(); scanErr != nil {
				return "", scanErr
			}

			// the stream was closed, so wait the retry delay and then reconnect,
			// unless the race is over (time.Sleep would not notice the cancellation)
			select {
			case <-ctx.Done():
				return "", ctx.Err()
			case <-time.After(retry):
			}
		}
	}

	wg.Add(2)
	go func() {
		defer wg.Done()
		text, err := events()
		if err == nil {
			result <- text
		}
	}()
	go func() {
		defer wg.Done()
		text, err := httpText(fmt.Sprintf("%s?%s", url, id), ctx)
		if err == nil {
			result <- text
		}
	}()

	<-result
	cancel()
	wg.Wait()

	return checked
}

var scenarios = []func(func(int) string) string{
	scenario1, scenario2, scenario3, scenario4, scenario5, scenario6, scenario7, scenario8, scenario9, scenario10, scenario11, scenario12,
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
