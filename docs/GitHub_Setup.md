# GitHub setup and upload

Remote: https://github.com/IITA-UUwp2/ghana-crop-type-mapping.git

The prepared package includes README.md, .gitignore, IITA.Rproj, docs/, scripts/, gee/ and reports/. The reviewed Word documents, PNG figures and aggregate result tables are included. data/, output/, archive/, R session state and environment files remain local. A fresh clone needs the local inputs described in Data_And_Reproducibility.md to reproduce the analysis. No model fitting or test assessment is part of repository preparation.

## Push the prepared commit yourself

Open a PowerShell terminal in the IITA project root:

```powershell
git status
git remote -v
git log -1 --oneline
git push -u origin main
```

Sign in using Git Credential Manager if prompted. Do not put a GitHub password or token in a script, remote URL or repository file. The push is intentionally left for the project owner.

If Git rejects the push because the remote already has commits, stop and inspect that history before integrating it. Do not force-push over existing work.

## Later report or code updates

Save the Word documents first. Review the changed files, stage the intended package, and inspect the staged summary before committing:

```powershell
git status --short
git add README.md .gitignore IITA.Rproj docs scripts gee reports
git diff --cached --stat
git commit -m "Update embeddings report and supporting material"
git push
```

A successful local commit is not an upload. Confirm the final commit appears on the GitHub repository after pushing. No open-source licence is assigned by these commands.