// Package parallel cancels the context of the other workers at the first error, and the
// functions return that error. It does not start the items that wait in the queue at that time.
package parallel

import (
	"context"
	"runtime"

	"golang.org/x/sync/errgroup"
)

func Map[T, R any](
	ctx context.Context,
	items []T,
	convert func(context.Context, T) (R, error),
) ([]R, error) {
	results := make([]R, len(items))
	group, ctx := errgroup.WithContext(ctx)
	group.SetLimit(runtime.NumCPU())
	for i, item := range items {
		group.Go(func() error {
			// The context ended while the item waited.
			if canceled := ctx.Err(); canceled != nil {
				return canceled
			}
			var err error
			results[i], err = convert(ctx, item)
			return err
		})
	}
	return results, group.Wait()
}

func Each[T any](ctx context.Context, items []T, visit func(context.Context, T) error) error {
	_, err := Map(ctx, items, func(ctx context.Context, item T) (struct{}, error) {
		return struct{}{}, visit(ctx, item)
	})
	return err
}
