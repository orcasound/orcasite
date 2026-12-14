import { Alert, Button, Typography } from "@mui/material";
import { useQueryClient } from "@tanstack/react-query";
import Head from "next/head";
import { useRouter } from "next/router";
import { useEffect, useRef, useState } from "react";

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
  // "rejected": the server refused the token. "unreachable": the request
  // failed, so the link may still be good and can be tried again.
  const [failed, setFailed] = useState<"rejected" | "unreachable">();
  // Set once signed in, so the button stays off while the page navigates
  // away and the spent token can't be sent a second time.
  const [signedIn, setSignedIn] = useState(false);
  // React may run an effect twice (it does in StrictMode for some versions).
  // The first run takes the token out of the URL, so a second must not read
  // the URL again and find it gone.
  const read = useRef(false);

  useEffect(() => {
    if (read.current) return;
    read.current = true;

    const found = new URLSearchParams(window.location.hash.slice(1)).get(
      "token",
    );
    // An empty token (a link ending "#token=") is as unusable as none.
    setToken(found || null);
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
        setSignedIn(true);
        await queryClient.invalidateQueries({
          queryKey: useGetCurrentUserQuery.getKey(),
        });
        // Replace rather than push, so Back doesn't return to a spent link.
        router.replace("/");
      } else {
        setFailed("rejected");
      }
    },
    onError: () => setFailed("unreachable"),
  });

  const unusable = failed === "rejected" || token === null;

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
            {failed === "unreachable" && (
              <Alert severity="error" sx={{ mb: 2 }}>
                We couldn&apos;t reach Orcasound. Your link should still work,
                so please try again.
              </Alert>
            )}
            <Button
              variant="contained"
              size="large"
              fullWidth
              disabled={!token || signIn.isPending || signedIn}
              onClick={() => {
                if (!token) return;
                setFailed(undefined);
                signIn.mutate({ token });
              }}
              sx={{
                backgroundColor: (theme) => theme.palette.accent4.main,
                "&:hover": {
                  backgroundColor: (theme) => theme.palette.accent4.dark,
                },
              }}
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
