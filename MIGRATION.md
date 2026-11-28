# Quarto migration — GitHub Pages

This package is additive: do not delete the original Jekyll repository. The original research.md and images/kk_prof.jpg are inputs to website/prepare.py.

1. Clone the existing repository. Create a backup branch from master, then a development branch.
2. Copy the contents of this ZIP into the repository root, including the hidden .github directory. Do not copy the outer ZIP folder itself.
3. Install Quarto from https://quarto.org/docs/get-started/ and Python 3 if necessary.
4. From the repository root run:
   python3 website/prepare.py
   quarto preview website
5. Check every page, bibliography links and the portrait. Review the generated website/research/index.qmd; the build regenerates it from root research.md. Update publication statuses in root research.md. Review experience and CV against your current CV; no dates or PDF have been invented.
6. Commit your changes and push the development branch. Open a pull request to master; the workflow builds without deploying on pull requests. Merge after checking.
7. On GitHub go to Settings > Pages > Build and deployment > Source > GitHub Actions. Go to Actions > Build and deploy Quarto website > Run workflow > master. Verify the deployed site.
8. To revert, select Deploy from a branch in Settings > Pages and master /(root), restoring the original Jekyll site (original files are untouched).

The original /research/ URL is preserved. Other old Jekyll URLs, presentation assets, and posts are not migrated by this starter. Before public launch check which old URLs are used and add redirects or copy assets as needed. The workflow is not live-tested here. GitHub Pages may require permissions or environment approval. The existing public photo and bibliography are copied locally during the build rather than redistributed in this ZIP.
