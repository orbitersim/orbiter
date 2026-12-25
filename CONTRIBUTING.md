# Contributing to Orbiter

Welcome and thank you for considering contributing to Orbiter!

This document is intended to serve as a start point for understanding the expectations set by the maintainers for new and existing contributors. It is a work in progress document that tracks the consensus reached in [this discussion](https://github.com/orbitersim/orbiter/issues/680)

The use of specific requirement levels (terms like **MUST**, **SHOULD**, **MAY**, and similar) in this document follows the definitions set out in [RFC 2119](https://www.rfc-editor.org/info/rfc2119/).

## Getting help?

If you have any question regarding getting started or reporting bugs, feel free to reach out to us.

Many of the maintainers have a presence on [Orbiter Forum](https://orbiter-forum.com), though often the best way to begin a conversation will be via the issue tracker as outlined below.

Please do bear in mind that Orbiter is a volunteer project with a fairly small community, and the team are often busy with personal matters. It may be a while before you get a reply or a review on your pull request.

## Report a bug

- Check if your bug has already been reported in the [issue tracker](https://github.com/orbitersim/orbiter/issues).
- If you can't find the bug or feature, please open a new issue.

## Making changes to Orbiter

It's a good idea to get familiar with how the simulator is built and get yourself set up with a good working environment. You can find some guidance on that in [this document](https://github.com/orbitersim/orbiter/blob/main/COMPILE.md), including an autobuild script.

Submissions to the Orbiter core fall under the project's MIT license and become part of the core project, therefore fallng under the scope of the guidance below. If you wish to retain full creative control over your work, consider releasing it as an Orbiter add-on module instead of submitting it to the Orbiter core. Occasionally, core submission **MAY** be rejected if the functionality would be better suited for this approach than being part of the core.

## Code style and standards

The Orbiter core itself was largely the work of a single developer prior to 2020, and as such has its own particular style.

Contributions **SHOULD** maintain this established style, unless there is good reason to divert from it. Personal stylistic choices are therefore discouraged in favour of this approach.

Contributions **MUST** seek to maintain backwards compatibility wherever possible. Breaking virtual method tables is expressly discouraged unless it is unavoidable.

Documentation to support the proposed changes **MUST** be included alongside the contribution as part of the pull request in cases where new functionality is being added, the simulation behaviour is being changed, or the development experience is altered.

Contributors **MUST** be prepared to discuss the changes they propose with maintainers and other contributors. Large features often require collaboration between several people. In essence, dropping a PR without comment is antisocial and discouraged. 

## Use of generative AI tools for contributors

We recognise the impact generative "AI" large language model (LLM) tools are having on the software development industry as a whole and on the open-source ecosystem in particular. While these tools allow for rapid prototyping and generation of code, they also impart a significantly increased reponsibility to maintainers for each contribution. Orbiter is a community project maintained by volunteers, and the pace, volume and quality of change offered by these tools is not appropriate or relevant here.

As such, contributions **MUST NOT** contain LLM-generated code, or code "co-authored" by an LLM, "AI Agent", or similar generative tool Contributions which are, or appear to be, produced in this manner will be rejected without review. Pull request messages explaining the changes contained in the code are also covered here. You **MUST** understand the code you are submitting and be able to describe it yourself.

Contributions **MAY** make use of _assistive_ tooling provided this is used in a way which does not result in generated content forming part of the contribution itself. This includes IDE features such as code completion (where this does not rely on generative AI), the use of LLM tooling to summarise documentation or language features, or for static analysis and debugging workflows. Where this sort of assistance is used, it **MUST** be made clear in your submission.

Pull requests **MUST** also be kept as small as is practical for the work they contain. Contributors **SHOULD** expect their pull request will be read by a human being, rather than an LLM, and structure them accordingly.

