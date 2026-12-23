# Contributing to Orcasound

Welcome to Orcasound! We're thrilled you're interested in contributing to the site.

- [Code of Conduct](#code-of-conduct)
- [Reporting Bugs](#reporting-bugs)
- [Requesting New Features](#requesting-new-features)
- [Contributing Code](#contributing-code)
- [Contacting Us](#contacting-us)
- [Resources](#resources)

## Code of Conduct

Please read and make sure you understand our [Code of Conduct](/CODE_OF_CONDUCT.md) before contributing to the project.

## Reporting Bugs

First, **ensure the bug was not already reported** by searching on GitHub under
[Issues](https://github.com/orcasound/orcasite/issues).

If you found a bug, you can help us by
[submitting a GitHub Issue](https://github.com/orcasound/orcasite/issues/new).
The best bug reports provide a detailed description of the issue and step-by-step instructions
for reliably reproducing the issue.

## Requesting New Features

You can request a new feature by [submitting a GitHub Issue](https://github.com/orcasound/orcasite/issues/new).

If you would like to implement a new feature, please first
[submit a GitHub Issue](https://github.com/orcasound/orcasite/issues/new) and
communicate your proposal so that the community can review and provide feedback. Getting
early feedback will help ensure your implementation work is accepted by the community.
This will also allow us to better coordinate our efforts and minimize duplicated effort.

## Contributing Code

Orcasite is currently covered by the [GNU Affero General Public License v3.0](https://github.com/orcasound/orcasite/blob/main/LICENSE). Permissions of this strongest copyleft license are conditioned on making available
complete source code of licensed works and modifications, which include larger works using a licensed
work, under the same license.  Copyright and license notices must be preserved.  Contributors provide
an express grant of patent rights.

If you are willing to follow the conditions of this license, check out the following links
to find an unassigned item to contribute to:

- ["Good first issue" GitHub issues for first-timers](https://github.com/orcasound/orcasite/labels/good%20first%20issue)
- [Project board](https://github.com/orgs/orcasound/projects/38/views/1)

Once you've chosen an issue and want to contribute code:

1. Fork the Orcasite repo.
2. Develop on a [feature branch](https://www.atlassian.com/git/tutorials/comparing-workflows/feature-branch-workflow).
3. Submit a PR.
    - To maintain a consistent style, we recommend running [Prettier](https://github.com/prettier/prettier) on js, and `mix format` before submission.
4. Once a PR is merged, we can throw it up onto the dev server to see how things look!

### Submitting a Pull Request

These rules apply to every pull request, whoever or whatever wrote the code. Contributions of any
size and experience level are welcome. If you're not sure where to start, ask in
[Zulip](https://orcasound.zulipchat.com/#narrow/stream/437031-orcasite).

**Agree on big changes first.** Small fixes can go straight to a pull request. For a new feature, a
new dependency or a change to how data is stored,
[open an issue](https://github.com/orcasound/orcasite/issues/new) first and describe the problem
you want to solve. Tests can show that code works, but not that it was the right thing to build.

**Own what you submit, and clean up your own mess.** Read your whole diff before you ask anyone else
to. You should be able to explain what it does, how it works, why you made each decision and how you
know it's right. If things break after your PR is merged, you're first in line to fix or revert it.
If you're not ready to do that, you're not ready to merge.

**Keep it focused.** Stick to one topic, with no unrelated changes. If it's too big for a person to
review, split it. Follow the style of the code around it.

**Respect licenses.** Only submit code and other material that can be shared under our
[AGPL license](LICENSE). That includes anything an AI tool copied from somewhere else.

**Show that it works.** Run the [tests](README.md#tests) and make sure they pass before you ask for
review, and say what you checked and what you didn't. Include a screenshot or short video for UI
changes, tests for new features, and docs for anything users will notice. When you fix a bug, add a
test that would have caught it.

**Ask early if you're unsure.** For feedback on something unfinished, open a draft pull request and
say what's rough or what you haven't read yet. It has to meet the rest of these rules once you mark
it ready for review.

**Write for people.** Keep descriptions, issues, comments and docs short and plain. Say why the
change is needed and link relevant issues. Use the naming conventions the project already uses.

To learn more about contributing well:

- [Tell me a story](https://www.youtube.com/watch?v=GOrKfCs-mr0), a talk by Saša Jurić on making pull
  requests easy to review
- [How to submit a contribution](https://opensource.guide/how-to-contribute/#how-to-submit-a-contribution),
  from Open Source Guides
- [Open Source Contribution Etiquette](http://tirania.org/blog/archive/2010/Dec-31.html) by Miguel de
  Icaza
- [Don't "Push" Your Pull Requests](https://www.igvita.com/2011/12/19/dont-push-your-pull-requests/)
  by Ilya Grigorik

### Using AI Tools

AI tools are welcome, and so is working without them. Please don't criticize anyone for either choice.
Along with the rules above:

- **Stay in the conversation.** An agent can write your code, but reviewers expect to be talking to
  you (a human). Don't set up your AI to open pull requests or post replies without you in the loop.
- **Edit what AI writes.** Before you post or commit AI-written text, check that it's true and cut
  whatever a reader doesn't need. Every minute you save by not reading it costs your reviewer a minute
  or more.
- **Label it.** If a comment, review or analysis is mostly AI-written, say so. A short "written by LLM"
  note or even a 🤖 emoji at the end is enough.
- **Confirm bugs before you report them.** If an AI tool finds a bug, check that it really happens
  before you open an issue, and say who it affects. If you couldn't confirm it, say that.
- **Leave [good first issues](https://github.com/orcasound/orcasite/labels/good%20first%20issue) for
  people, not AI.** They're there to help someone learn the project.

Maintainers may close a pull request if its author can't explain it or hasn't tested it.

### Review and Merging

- Required checks have to pass.
- Every review comment, from a person or a bot, gets a fix or a short reason why not.
- Risky changes need approval from a maintainer who isn't the author. An AI review doesn't count. If
  the author has write access and nobody has reviewed it after 1 week, a maintainer can merge it
  anyway, even their own PRs. They say on the pull request that it wasn't reviewed, so someone can
  look at it later, and check that it works once it's deployed.
- If you don't have write access to the repo, a maintainer reviews and merges your pull request. If you
  do have write access, you can merge changes once checks pass and any approval they need is in. For
  larger changes, tag the people affected, say when you plan to merge, and leave it open 1 week for
  comments.
- If your pull request goes quiet for a week, post a reminder there or in Zulip.

When you review someone's work, explain your reasoning and point out what works, not only what
doesn't. Many people here are volunteers, so a thank you goes a long way.

Changes to any of these are risky:

- Database schema and migrations
- Accounts, sign-in and permissions
- Deployment, configuration and CI
- Audio: how it's ingested, stored, listed and played
- Time: timestamps, offsets and time zones
- These rules, and any instructions we give AI tools

**Emergencies.** If the site is down, data is at risk or there's a security problem, a maintainer can
override these rules and merge. They explain why on the pull request, and another maintainer reviews
it afterwards.

## Contacting Us

### Questions?

We are happy to answer as best we can any question you have about Orcasite.
There are multiple ways you can ask questions:

- Using the [Zulip channel](https://orcasound.zulipchat.com/#narrow/stream/437031-orcasite)
- Using [Github discussions](https://github.com/orcasound/orcasite/discussions)

### Meetings

We meet for one hour every other Wednesday via Google Meet.  You can request a calendar invite or check the
[Zulip channel](https://orcasound.zulipchat.com/#narrow/stream/437031-orcasite) for the latest meeting
date and time information.

- [Request a calendar invite](https://forms.gle/Tegj4x6qxWx7PSes5)
- [Meeting link](https://meet.google.com/igp-gpdr-wwu)
- [Figma](https://www.figma.com/design/41JuvNkXJhTUob8HMsJiNC/Orcasite%3A-design-updates?node-id=882-3971)

### Maintainers

If you have any questions about parts of the architecture and site, these are contributors with context about various parts:

- [Paul Cretu](https://github.com/paulcretu) - Orcanode, streaming backend, ffmpeg
- [Skander Mzali](https://github.com/skanderm) - Elixir backend, JS/React frontend

## Resources

### Learning resources
If you're new to Elixir (or JS and React), that's no problem! Here are some resources for learning what they're about.

#### Elixir

- [Official Elixir Documentation](https://elixir-lang.org/getting-started/introduction.html) - An excellent place to get started.
- [Elixir Forum](https://elixirforum.com/) - A huge repository of discussion and answered questions
- [Elixir Slack](https://elixir-slackin.herokuapp.com/) - Super friendly bunch of people
- [Absinthe](https://hexdocs.pm/absinthe/overview.html) - Elixir library for GraphQL
- [Umbrella Projects](https://elixirforum.com/t/resources-on-how-to-build-and-structure-umbrella-projects-using-phoenix-1-3/11225) - Forum post with various resources for building a distributed architecture

##### Some cool videos

- [Micropatterns in Elixir](https://www.youtube.com/watch?v=9uvp4h7gXHg) - Great video on how to think about recursion to solve problems
- [An intro to OTP](https://www.youtube.com/watch?v=CJT8wPnmjTM) - Overview of OTP supvervision trees
- [Fred Hebert - The Hitchhiker's Guide to the Unexpected](https://www.youtube.com/watch?v=W0BR_tWZChQ) - There's a good section on a real-world supervision trees
- [ElixirConf - GraphQL with Absinthe & Dataloader](https://www.youtube.com/watch?v=m26i1L2D7Yk)
- [ElixirDaze - Phoenix Contexts](https://www.youtube.com/watch?v=l3VgbSgo71E) - Great video on how to think about Phoenix Contexts
- [Domain Driven Design: The Good Parts](https://www.youtube.com/watch?v=U6CeaA-Phqo) - Real-world contexts using DDD
- [DDD & Microservices](https://www.youtube.com/watch?v=yPvef9R3k-M) - Not Elixir specific, but an overview of how a distributed system can interact

#### React/JS/Frontend

- [React Docs](https://reactjs.org/docs/getting-started.html) - much like Elixir, a great place to start
- [GraphQL Docs](https://graphql.org/learn/) - General GraphQL docs
- [Apollo GraphQL](https://www.apollographql.com/docs/react/) - Javascript library for GraphQL

### Example codebases
Some of these are convenient for reference:

- [Evercam](https://github.com/evercam/evercam-server/) - Good example of supervision trees
