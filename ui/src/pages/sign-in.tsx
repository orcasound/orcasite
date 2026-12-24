import { Divider } from "@mui/material";
import Head from "next/head";
import { useRouter } from "next/navigation";
import { useState } from "react";

import SignInForm from "@/components/auth/SignInForm";
import SignInLinkForm from "@/components/auth/SignInLinkForm";
import { getAuthLayout } from "@/components/layouts/AuthLayout";
import {
  useRequestSignInLinkMutation,
  useSignInWithPasswordMutation,
} from "@/graphql/generated";
import type { NextPageWithLayout } from "@/pages/_app";

const SignInPage: NextPageWithLayout = () => {
  const router = useRouter();

  const [errors, setErrors] = useState<string[]>([]);

  const submitSignIn = useSignInWithPasswordMutation({
    onMutate: () => {
      setErrors([]);
    },
    onSuccess: ({ signInWithPassword }) => {
      if (signInWithPassword) {
        const { user, errors } = signInWithPassword;

        if (errors && errors?.length > 0) {
          setErrors(
            errors.flatMap((error) => {
              const message = error?.message || error?.code;
              if (typeof message === "string") {
                return [message];
              }
              return [];
            }),
          );
        }

        if (user) {
          router.push("/");
        }
      }
    },
    onError: (error: Error) => {
      setErrors([error.message]);
    },
  });

  const requestLink = useRequestSignInLinkMutation();
  // The server answers null, alongside a rate_limited error, when it refuses
  // a request. Our GraphQL client doesn't throw when the answer has data, so
  // only a true answer counts as sent.
  const refused =
    requestLink.isSuccess && requestLink.data?.requestSignInLink !== true;
  const linkSent = requestLink.isSuccess && !refused;
  const linkError = requestLink.error
    ? signInLinkError(requestLink.error)
    : refused
      ? signInLinkError(new Error("rate_limited"))
      : undefined;

  return (
    <div>
      <Head>
        <title>Sign in | Orcasound</title>
      </Head>

      <main>
        <SignInForm onSubmit={submitSignIn.mutate} errors={errors} />
        <Divider sx={{ my: 3 }}>or</Divider>
        <SignInLinkForm
          onSubmit={requestLink.mutate}
          onEdit={requestLink.reset}
          sent={linkSent}
          submitting={requestLink.isPending}
          error={linkError}
        />
      </main>
    </div>
  );
};

// The server answers rate_limited when too many links were asked for, for an
// address or from one place; anything else is a failure to reach it.
function signInLinkError(error: unknown) {
  return /rate_limited|Too many/i.test(
    String(error instanceof Error ? error.message : error),
  )
    ? "Too many sign-in links were asked for. Try again in a while."
    : "We couldn't ask for a sign-in link just now. Please try again.";
}

SignInPage.getLayout = getAuthLayout;

export default SignInPage;
