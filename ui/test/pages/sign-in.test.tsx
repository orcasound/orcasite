import { stubGraphql } from "@test/graphql";
import { renderWithProviders, screen } from "@test/utils";
import userEvent from "@testing-library/user-event";

import SignInPage from "@/pages/sign-in";

// The page takes its router from next/navigation, which the test helpers
// don't provide.
vi.mock("next/navigation", () => ({ useRouter: () => ({ push: vi.fn() }) }));

async function askForLink(answer: boolean | null) {
  stubGraphql({ requestSignInLink: () => ({ requestSignInLink: answer }) });
  const { user } = renderWithProviders(<SignInPage />);

  await user.type(
    screen.getByLabelText(/email for a sign-in link/i),
    "orca@example.test",
  );
  await user.click(
    screen.getByRole("button", { name: /email me a sign-in link/i }),
  );
}

describe("asking for a sign-in link", () => {
  it("says a link was sent when the server accepts the request", async () => {
    await askForLink(true);

    expect(await screen.findByRole("alert")).toHaveTextContent(
      /we've emailed it a link/i,
    );
  });

  it("says too many were asked for when the server refuses", async () => {
    await askForLink(null);

    expect(await screen.findByRole("alert")).toHaveTextContent(
      /too many sign-in links/i,
    );
    expect(screen.queryByText(/we've emailed it a link/i)).toBeNull();
  });

  it("clears the message when the address is edited", async () => {
    await askForLink(true);
    await screen.findByRole("alert");

    await userEvent.type(
      screen.getByLabelText(/email for a sign-in link/i),
      "x",
    );

    expect(screen.queryByRole("alert")).toBeNull();
  });
});
