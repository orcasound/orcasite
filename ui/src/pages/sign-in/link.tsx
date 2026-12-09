import { Alert, Button, Typography } from "@mui/material";
import { useQueryClient } from "@tanstack/react-query";
import Head from "next/head";
import { useRouter } from "next/router";
import { useEffect, useState } from "react";

import { getAuthLayout } from "@/components/layouts/AuthLayout";
import Link from "@/components/Link";
import {
  useGetCurrentUserQuery,
  useSignInWithLinkMutation,
} from "@/graphql/generated";
import type { NextPageWithLayout } from "@/pages/_app";

// The page an emailed sign-in link opens. The token is in the URL's fragment,
// which browsers don't send to the server. Signing in waits for a click, so a
// mail scanner that opens the link doesn't use up the token.
const SignInLinkPage: NextPageWithLayout = () => {
  const router = useRouter();
  const queryClient = useQueryClient();
  // undefined until the fragment has been read, then null if there was none.
  const [token, setToken] = useState<string | null>();
  const [failed, setFailed] = useState(false);

  useEffect(() => {
    const found = new URLSearchParams(window.location.hash.slice(1)).get(
      "token",
    );
    setToken(found);
    // Take the token out of the address bar and the browser's history.
    if (found) {
      window.history.replaceState(
        null,
        "",
        window.location.pathname + window.location.search,
      );
    }
  }, []);

  const signIn = useSignInWithLinkMutation({
    onSuccess: async ({ signInWithLink }) => {
      if (signInWithLink?.user) {
        await queryClient.invalidateQueries({
          queryKey: useGetCurrentUserQuery.getKey(),
        });
        router.push("/");
      } else {
        setFailed(true);
      }
    },
    onError: () => setFailed(true),
  });

  const unusable = failed || token === null;

  return (
    <div>
      <Head>
        <title>Sign in | Orcasound</title>
      </Head>

      <main>
        {unusable ? (
          <Alert severity="warning">
            This sign-in link has expired or has already been used.{" "}
            <Link href="/sign-in">Ask for a new one</Link>.
          </Alert>
        ) : (
          <>
            <Typography variant="body1" sx={{ textAlign: "center", mb: 2 }}>
              Sign in to Orcasound with the link from your email.
            </Typography>
            <Button
              variant="contained"
              size="large"
              fullWidth
              disabled={!token || signIn.isPending}
              onClick={() => token && signIn.mutate({ token })}
            >
              Sign in
            </Button>
          </>
        )}
      </main>
    </div>
  );
};

SignInLinkPage.getLayout = getAuthLayout;

export default SignInLinkPage;
