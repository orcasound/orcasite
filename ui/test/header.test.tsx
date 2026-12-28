import { stubGraphql } from "@test/graphql";
import { renderWithProviders, screen, waitFor, within } from "@test/utils";

import Header from "@/components/Header";

describe("signing out", () => {
  it("opens the server confirmation in the same tab from both menus", async () => {
    stubGraphql({
      getCurrentUser: () => ({
        currentUser: { id: "1", admin: false, moderator: false },
      }),
    });
    const { user } = renderWithProviders(<Header />);
    const link = await screen.findByRole("link", { name: /sign out/i });
    expect(link).toHaveAttribute("href", "/sign-out");
    expect(link).not.toHaveAttribute("target");

    await user.click(screen.getByRole("button", { name: /open menu/i }));
    const menu = await screen.findByRole("list");
    const mobileLink = within(menu).getByRole("link", { name: /sign out/i });
    expect(mobileLink).toHaveAttribute("href", "/sign-out");
    expect(mobileLink).not.toHaveAttribute("target");
  });

  it("does not offer sign out to a visitor", async () => {
    stubGraphql({
      getCurrentUser: () => ({ currentUser: null }),
    });
    const { queryClient, user } = renderWithProviders(<Header />);
    await waitFor(() =>
      expect(queryClient.getQueryData(["getCurrentUser"])).toEqual({
        currentUser: null,
      }),
    );
    expect(screen.queryByRole("link", { name: /sign out/i })).toBeNull();

    await user.click(screen.getByRole("button", { name: /open menu/i }));
    const menu = await screen.findByRole("list");
    expect(within(menu).queryByRole("link", { name: /sign out/i })).toBeNull();
  });
});
