defmodule Orcasite.Repo.Migrations.DropUnusedFeedSegmentIndexes do
  @moduledoc """
  Drops three indexes on feed_segments that production hardly reads.

  The table has tens of millions of rows and takes a new one every second or two, so
  the indexes are dropped, and on rollback rebuilt, concurrently: a plain DROP INDEX
  or CREATE INDEX would block segment ingestion. That can't run in a transaction, so
  either direction can stop partway; both are safe to run again.

  Rolling back needs about 2.2 GB of free space on production.
  """

  use Ecto.Migration

  @disable_ddl_transaction true
  @disable_migration_lock true

  def up do
    drop_if_exists index(:feed_segments, [:feed_id], concurrently: true)

    drop_if_exists index(:feed_segments, [:feed_id, :inserted_at], concurrently: true)

    drop_if_exists index(:feed_segments, [:bucket], concurrently: true)
  end

  # A concurrent build that is interrupted leaves an invalid index behind under the same
  # name, so each index is dropped before it is built.
  def down do
    drop_if_exists index(:feed_segments, [:bucket], concurrently: true)
    create index(:feed_segments, [:bucket], concurrently: true)

    drop_if_exists index(:feed_segments, [:feed_id, :inserted_at], concurrently: true)
    create index(:feed_segments, [:feed_id, :inserted_at], concurrently: true)

    drop_if_exists index(:feed_segments, [:feed_id], concurrently: true)
    create index(:feed_segments, [:feed_id], concurrently: true)
  end
end
