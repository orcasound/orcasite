import Head from "next/head";
import { useParams, useSearchParams } from "next/navigation";

import BoutPage from "@/components/Bouts/BoutPage";
import { getSimpleLayout } from "@/components/layouts/SimpleLayout";
import LoadingSpinner from "@/components/LoadingSpinner";
import { AudioCategory, useFeedQuery } from "@/graphql/generated";
import type { NextPageWithLayout } from "@/pages/_app";

/** The date a search parameter gives, or undefined if it is missing or no date. */
function dateParam(value: string | null) {
  const date = value ? new Date(value) : undefined;
  return date && !isNaN(date.getTime()) ? date : undefined;
}

const NewBoutPage: NextPageWithLayout = () => {
  const params = useParams<{ feedSlug?: string }>();

  const searchParams = useSearchParams();

  const feedSlug = params?.feedSlug;
  // `time` is where the play head starts, and `until` how far the timeline
  // reaches, for a link to a stretch of the recording. `until` isn't the
  // bout's end: a moderator still marks that.
  const targetTime = dateParam(searchParams.get("time"));
  const until = dateParam(searchParams.get("until"));
  const audioCategories = Object.values(AudioCategory);
  const categoryParam = searchParams.get("category");
  const targetAudioCategory = audioCategories.find(
    (category) => category === categoryParam?.toUpperCase(),
  ) as AudioCategory | undefined;

  const feedQueryResult = useFeedQuery(
    { slug: feedSlug || "" },
    { enabled: !!feedSlug },
  );
  const feed = feedQueryResult.data?.feed;

  if (!feedSlug || feedQueryResult.isLoading)
    return <LoadingSpinner sx={{ mt: 5 }} />;
  if (!feed) return <p>Feed not found</p>;

  return (
    <div>
      <Head>
        <title>New Bout | Orcasound</title>
      </Head>

      <main>
        <BoutPage
          isNew={true}
          feed={feed}
          targetTime={targetTime}
          until={until}
          targetAudioCategory={targetAudioCategory}
        />
      </main>
    </div>
  );
};

NewBoutPage.getLayout = getSimpleLayout;

export default NewBoutPage;
