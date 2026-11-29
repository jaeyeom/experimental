package a

import (
	"context"
	"testing"
	"testing/synctest"
	"time"
	clock "time"

	other "example.com/other/time"
)

type fakeClock interface{ Sleep(d time.Duration) }

func pollBudget() int { return 0 }

func TestZeroYields(t *testing.T) {
	time.Sleep(0)
	const none = 0
	time.Sleep(none)
	clock.Sleep(0)
}

func TestConditionPolls(t *testing.T) {
	for !ready() {
		time.Sleep(10 * time.Millisecond)
	}
	deadline := time.Now().Add(5 * time.Second)
	for time.Now().Before(deadline) {
		time.Sleep(10 * time.Millisecond)
	}
	for i := 0; !ready() && i < 100; i++ {
		time.Sleep(10 * time.Millisecond)
	}
	attempts := pollBudget()
	for i := 0; i < attempts; i++ {
		time.Sleep(10 * time.Millisecond)
	}
}

func TestCountedLoopThatReturnsIsABoundedPoll(t *testing.T) {
	for i := 0; i < 3; i++ {
		if ready() {
			return
		}
		time.Sleep(10 * time.Millisecond)
	}
}

func TestLoopsWithAnExit(t *testing.T) {
	for {
		if ready() {
			break
		}
		time.Sleep(10 * time.Millisecond)
	}
	for range 50 {
		if ready() {
			return
		}
		<-time.After(10 * time.Millisecond)
	}
}

func TestLabeledBreakLeavesTheLoop(t *testing.T) {
	c := make(chan int)
outer:
	for {
		select {
		case <-c:
			break outer
		default:
		}
		time.Sleep(10 * time.Millisecond)
	}
}

func TestGotoOutOfTheLoop(t *testing.T) {
	for {
		if ready() {
			goto done
		}
		time.Sleep(10 * time.Millisecond)
	}
done:
	t.Log("ready")
}

func TestTimeoutBoundsAWait(t *testing.T) {
	done := make(chan bool)
	select {
	case <-done:
	case <-time.After(5 * time.Second):
		t.Fatal("timed out")
	}
	ctx := context.Background()
	select {
	case <-ctx.Done():
	case <-time.After(time.Second):
	}
	select {
	case <-time.After(time.Second):
	default:
	}
}

func TestSynctestBubbleUsesAFakeClock(t *testing.T) {
	synctest.Test(t, func(t *testing.T) {
		time.Sleep(time.Hour)
		<-time.After(time.Minute)
		go func() {
			time.Sleep(time.Second)
		}()
		synctest.Wait()
	})
}

func otherSleepsAreDifferentCalls(c fakeClock) {
	c.Sleep(time.Hour)
	other.Sleep(time.Second)
}

func blockForever() {
	select {}
}
