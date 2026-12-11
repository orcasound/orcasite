import { stubGraphql } from "@test/graphql";
import { renderWithProviders, screen, waitFor } from "@test/utils";

import SignInLinkPage from "@/pages/sign-in/link";

const user = {
  id: "1",
  email: "orca@example.test",
  admin: false,
  moderator: true,
};

function openLink(hash: string) {
  window.history.replaceState(null, "", "/sign-in/link" + hash);
}

describe("the page an emailed sign-in link opens", () => {
  afterEach(() => window.history.replaceState(null, "", "/"));

  it("signs in only when the button is pressed, then goes home", async () => {
    openLink("#token=abc.def");
    const fetch = stubGraphql({
      signInWithLink: (variables: { token: string }) => ({
        signInWithLink:
          variables.token === "abc.def" ? { user, errors: null } : null,
      }),
      getCurrentUser: () => ({ currentUser: user }),
    });

    const { user: person, router } = renderWithProviders(<SignInLinkPage />);

    // A mail scanner that loads the page doesn't sign anyone in.
    const button = await screen.findByRole("button", { name: /sign in/i });
    expect(fetch).not.toHaveBeenCalled();
    // And the token is gone from the address bar.
    expect(window.location.hash).toBe("");

    await person.click(button);
    await waitFor(() => expect(router.replace).toHaveBeenCalledWith("/"));
  });

  it("says the link is spent when the server refuses it", async () => {
    openLink("#token=used");
    stubGraphql({
      signInWithLink: () => ({
        signInWithLink: { user: null, errors: [{ code: "invalid_link" }] },
      }),
    });

    const { user: person, router } = renderWithProviders(<SignInLinkPage />);
    await person.click(await screen.findByRole("button", { name: /sign in/i }));

    expect(await screen.findByRole("alert")).toHaveTextContent(
      /expired or has already been used/i,
    );
    expect(router.replace).not.toHaveBeenCalled();
  });

  it.each(["", "#token="])("says the link %j is unusable", async (hash) => {
    openLink(hash);
    renderWithProviders(<SignInLinkPage />);

    expect(await screen.findByRole("alert")).toHaveTextContent(
      /expired or has already been used/i,
    );
  });

  it("keeps the button off once signed in, while the page moves on", async () => {
    openLink("#token=abc.def");
    stubGraphql({
      signInWithLink: () => ({ signInWithLink: { user, errors: null } }),
      getCurrentUser: () => ({ currentUser: user }),
    });

    const { user: person, router } = renderWithProviders(<SignInLinkPage />);
    const button = await screen.findByRole("button", { name: /sign in/i });
    await person.click(button);

    await waitFor(() => expect(router.replace).toHaveBeenCalled());
    expect(button).toBeDisabled();
  });

  it("offers a retry when the server can't be reached", async () => {
    openLink("#token=abc.def");
    const fetch = vi
      .fn()
      .mockRejectedValueOnce(new TypeError("Failed to fetch"));
    vi.stubGlobal("fetch", fetch);

    const { user: person } = renderWithProviders(<SignInLinkPage />);
    await person.click(await screen.findByRole("button", { name: /sign in/i }));

    expect(await screen.findByRole("alert")).toHaveTextContent(
      /couldn't reach orcasound/i,
    );
    expect(screen.getByRole("button", { name: /sign in/i })).toBeEnabled();
  });
});
