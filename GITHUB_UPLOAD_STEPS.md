# GitHub Upload Steps

These steps assume the repository root is:

```text
/Users/mindra/@HIBAHLPDP/Olah/Paper Stunting
```

## Before upload

1. Review:
   - `README.md`
   - `LICENSE`
   - `CITATION.cff`
   - `RELEASE_CHECKLIST.md`
2. Replace the placeholder URL in:
   - `.github/ISSUE_TEMPLATE/config.yml`
3. Decide the final GitHub repository name.

Suggested name:

```text
paper-stunting-indonesia
```

## If using the GitHub web UI

1. Create a new empty repository on GitHub.
2. Do not initialize it with a README, license, or `.gitignore`.
3. In Terminal:

```sh
cd "/Users/mindra/@HIBAHLPDP/Olah/Paper Stunting"
git add .
git commit -m "Initialize reproducibility repository for Paper Stunting"
git remote add origin https://github.com/<USERNAME>/paper-stunting-indonesia.git
git push -u origin main
```

4. Create a release from the GitHub UI using `GITHUB_RELEASE_DRAFT.md`.

## If using GitHub CLI

1. Authenticate first if needed:

```sh
gh auth login
```

2. Then run:

```sh
cd "/Users/mindra/@HIBAHLPDP/Olah/Paper Stunting"
git add .
git commit -m "Initialize reproducibility repository for Paper Stunting"
gh repo create paper-stunting-indonesia --public --source=. --remote=origin --push
```

3. Optionally create the first tag and release:

```sh
git tag v1.0.0
git push origin v1.0.0
```

## If git identity is not configured

If `git commit` fails because `user.name` or `user.email` is missing:

```sh
git config user.name "Your Name"
git config user.email "your.email@example.com"
```

Or set them globally:

```sh
git config --global user.name "Your Name"
git config --global user.email "your.email@example.com"
```

## Recommended first release title

```text
v1.0.0 - Initial public reproducibility package
```
