import { renderWithProviders, screen } from "@test/utils";

import SignInLinkForm from "./SignInLinkForm";

describe("SignInLinkForm", () => {
  it("asks for a link for the address typed in", async () => {
    const onSubmit = vi.fn();
    const { user } = renderWithProviders(
      <SignInLinkForm onSubmit={onSubmit} />,
    );

    await user.type(
      screen.getByLabelText(/email for a sign-in link/i),
      "orca@example.test",
    );
    await user.click(
      screen.getByRole("button", { name: /email me a sign-in link/i }),
    );

    expect(onSubmit).toHaveBeenCalledWith({ email: "orca@example.test" });
  });

  it("says a link was sent without saying whether the account exists", () => {
    renderWithProviders(<SignInLinkForm onSubmit={vi.fn()} sent />);

    expect(screen.getByRole("alert")).toHaveTextContent(
      /if there's an orcasound account for that address/i,
    );
  });

  it("shows an error it is given", () => {
    renderWithProviders(
      <SignInLinkForm onSubmit={vi.fn()} error="Too many links" />,
    );

    expect(screen.getByRole("alert")).toHaveTextContent("Too many links");
  });
});
