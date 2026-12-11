import { Alert, Button, TextField } from "@mui/material";
import { FormEvent, useState } from "react";

type SignInLinkFormProps = {
  onSubmit: (args: { email: string }) => void;
  // Called when the address is edited, so a message about the address
  // submitted before can be cleared.
  onEdit?: () => void;
  // Set once the request has been made. The reply is the same whether or not
  // the address has an account, so the message is too.
  sent?: boolean;
  submitting?: boolean;
  error?: string;
};

export default function SignInLinkForm({
  onSubmit,
  onEdit,
  sent,
  submitting,
  error,
}: SignInLinkFormProps) {
  const [email, setEmail] = useState("");

  const handleSubmit = (event: FormEvent<HTMLFormElement>) => {
    event.preventDefault();
    onSubmit({ email });
  };

  return (
    <form onSubmit={handleSubmit} aria-label="Sign in with an emailed link">
      <TextField
        label="Email for a sign-in link"
        variant="outlined"
        margin="normal"
        type="email"
        required
        fullWidth
        value={email}
        onChange={(event) => {
          setEmail(event.target.value);
          onEdit?.();
        }}
      />
      {error && (
        <Alert severity="error" sx={{ marginTop: 2, marginBottom: 2 }}>
          {error}
        </Alert>
      )}
      {sent && (
        <Alert severity="info" sx={{ marginTop: 2, marginBottom: 2 }}>
          If there&apos;s an Orcasound account for that address, we&apos;ve
          emailed it a link. The link works once, for the next 15 minutes.
        </Alert>
      )}
      <Button
        type="submit"
        variant="outlined"
        size="large"
        fullWidth
        disabled={submitting}
        sx={{ marginTop: 2 }}
      >
        Email me a sign-in link
      </Button>
    </form>
  );
}
