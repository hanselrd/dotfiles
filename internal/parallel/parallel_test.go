package parallel_test

import (
	"context"
	"errors"
	"slices"
	"sync/atomic"
	"testing"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/parallel"
)

func TestMap(t *testing.T) {
	t.Parallel()
	items := lo.Range(100)
	got, err := parallel.Map(
		t.Context(),
		items,
		func(_ context.Context, n int) (int, error) { return n * n, nil },
	)
	if err != nil {
		t.Fatal(err)
	}
	for i, square := range got {
		if square != i*i {
			t.Fatalf("results[%d] = %d, want %d", i, square, i*i)
		}
	}
}

func TestEach_FirstError(t *testing.T) {
	t.Parallel()
	boom := errors.New("boom")
	err := parallel.Each(t.Context(), []int{1, 2, 3}, func(_ context.Context, n int) error {
		if n == 2 {
			return boom
		}
		return nil
	})
	if !errors.Is(err, boom) {
		t.Errorf("err = %v, want %v", err, boom)
	}
}

func TestMap_Canceled(t *testing.T) {
	t.Parallel()
	ctx, cancel := context.WithCancel(t.Context())
	cancel()
	var calls atomic.Int64
	_, err := parallel.Map(ctx, lo.Range(50), func(_ context.Context, n int) (int, error) {
		calls.Add(1)
		return n, nil
	})
	if !errors.Is(err, context.Canceled) {
		t.Errorf("err = %v, want %v", err, context.Canceled)
	}
	if got := calls.Load(); got != 0 {
		t.Errorf("convert was called %d times, want 0", got)
	}
}

func TestEach(t *testing.T) {
	t.Parallel()
	seen := make(chan int, 3)
	items := []int{1, 2, 3}
	err := parallel.Each(t.Context(), items, func(_ context.Context, n int) error {
		seen <- n
		return nil
	})
	if err != nil {
		t.Fatal(err)
	}
	close(seen)
	got := lo.ChannelToSlice(seen)
	slices.Sort(got)
	if !slices.Equal(got, items) {
		t.Errorf("visited %v, want %v", got, items)
	}
}
