import { useQuery } from "@tanstack/react-query";

import { fetcher } from "@/graphql/client";
import {
  DetectionsDocument,
  DetectionsQuery,
  DetectionsQueryVariables,
} from "@/graphql/generated";
import { fetchAllPages } from "@/utils/fetchAllPages";

type DetectionResult = NonNullable<
  NonNullable<DetectionsQuery["detections"]>["results"]
>[number];

/**
 * Every detection for a feed in a time range.
 *
 * The server returns 100 detections unless asked for more, and a busy bout
 * can have more than that, so this asks for page after page.
 */
export function useAllDetections(variables: {
  feedId: string;
  startTime: Date;
  endTime: Date;
}) {
  const { feedId, startTime, endTime } = variables;
  return useQuery({
    queryKey: ["detections", "all", variables],
    queryFn: () =>
      fetchAllPages<DetectionResult>(async (offset, limit) => {
        const data = await fetcher<DetectionsQuery, DetectionsQueryVariables>(
          DetectionsDocument,
          {
            feedId,
            filter: {
              timestamp: {
                greaterThanOrEqual: startTime,
                lessThanOrEqual: endTime,
              },
            },
            sort: [
              { field: "TIMESTAMP", order: "ASC" },
              { field: "ID", order: "ASC" },
            ],
            offset,
            limit,
          },
        )();
        return {
          results: data.detections?.results ?? [],
          hasNextPage: data.detections?.hasNextPage ?? false,
        };
      }),
  });
}
