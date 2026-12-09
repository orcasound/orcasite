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
          sent={requestLink.isSuccess}
          submitting={requestLink.isPending}
        />
      </main>
    </div>
  );
};

SignInPage.getLayout = getAuthLayout;

export default SignInPage;
