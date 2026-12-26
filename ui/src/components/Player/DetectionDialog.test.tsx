import { stubGraphql } from "@test/graphql";
import { renderWithProviders, screen, waitFor } from "@test/utils";

import DetectionDialog from "./DetectionDialog";

it("shows the confirmation after a report and resets the form on reopen", async () => {
  const submitDetection = vi.fn(() => ({
    submitDetection: { result: { id: "1" }, errors: [] },
  }));
  stubGraphql({ submitDetection });
  const { user } = renderWithProviders(
    <DetectionDialog
      feed={{ id: "1", slug: "test-feed" }}
      timestamp={1700000000}
      isPlaying
      getPlayerTime={() => 0}
      listenerCount={1}
    >
      <button>Report</button>
    </DetectionDialog>,
  );

  const open = screen.getByRole("button", { name: "Report" });
  await user.click(open);
  const submit = screen.getByRole("button", { name: "SUBMIT" });
  expect(submit).toBeDisabled();
  await user.click(screen.getByLabelText("WHALE"));
  await user.type(screen.getByRole("textbox"), "Clicks");
  await user.click(submit);

  expect(await screen.findByText("Thank you for reporting")).toBeVisible();
  expect(submitDetection).toHaveBeenNthCalledWith(
    1,
    expect.objectContaining({ description: "Clicks" }),
  );
  expect(screen.queryByRole("textbox")).toBeNull();
  expect(screen.getByRole("link", { name: "SEE REPORTS" })).toHaveAttribute(
    "href",
    "/reports",
  );

  await user.click(screen.getByRole("button", { name: "BACK" }));
  await waitFor(() => expect(screen.queryByRole("dialog")).toBeNull());
  await user.click(open);
  expect(screen.getByRole("button", { name: "SUBMIT" })).toBeDisabled();
  expect(screen.getByRole("textbox")).toHaveValue("");
  await user.click(screen.getByLabelText("WHALE"));
  await user.click(screen.getByRole("button", { name: "SUBMIT" }));
  expect(await screen.findByText("Thank you for reporting")).toBeVisible();
  expect(submitDetection).toHaveBeenNthCalledWith(
    2,
    expect.objectContaining({ description: "" }),
  );
});
