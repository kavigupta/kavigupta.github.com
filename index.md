---
layout: default
title: Home
---

## About Me

<div style="display: flex; flex-wrap: wrap; align-items: center; margin-bottom: 1rem;">
    <img alt="Kavi Gupta" src="{{ site.baseurl }}/resources/2026-04-13/kavi-2026-04.jpg" style="width: 40%; min-width: 180px; max-width: 100%; height: auto; border-radius: 8px; margin: 0;">
    <p style="width: 60%; font-size: 1.3rem; margin: 0 0 0 1rem; flex: 1;">
        Hello there! I'm Kavi Gupta, a PhD candidate at MIT, studying neurosymbolic approaches to machine learning, with a focus on
        interpretability. I am advised by <a href="https://people.csail.mit.edu/asolar/">Prof. Armando Solar-Lezama</a>. Contact me at
        kavig at mit dot edu.
    </p>
</div>

## Recent Papers

### <a href="{{ site.baseurl }}/resources/2026-12-04/camera-ready-2026-11-30-2142-full.pdf" style="text-decoration: none; color: inherit;">E-Stitch</a>

**K. Gupta\***, M. Bowers\*, A. Solar-Lezama. *"E-Stitch: Top-Down Library Learning with E-Graphs."* Proceedings of the ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages (2027). [First two authors contributed equally.]

<p>
    <a href="{{ site.baseurl }}/resources/2026-12-04/camera-ready-2026-11-30-2142-full.pdf" style="text-decoration: none; color: inherit;">
        <img alt="E-Stitch figure" src="{{ site.baseurl }}/resources/2026-12-04/intro-molecules.png"
            style="max-width: 100%; height: auto;">
    </a>
</p>

We remove one of the key limitations of top-down library learning by introducing E-Stitch, an algorithm
that can efficiently learn abstractions in corpora of programs even when the programs are not syntactically similar,
by using e-graphs to represent equivalences over programs, and demonstrate that E-Stitch is far more scalable than
existing methods that handle equivalences.

### <a href="https://www.biorxiv.org/content/10.64898/2026.11.03.763976v1" style="text-decoration: none; color: inherit;">Frame Alignment Confound (Preprint)</a>

**K. Gupta**, B. Wang, P. A. Sharp, C. B. Burge, A. Solar-Lezama. *"Neural RNA splicing models rely on reading frame information unavailable to the splicing machinery."* bioRxiv (2026).

<p>
    <a href="https://www.biorxiv.org/content/10.64898/2026.11.03.763976v1" style="text-decoration: none; color: inherit;">
        <img alt="Frame Alignment Confound figure" src="{{ site.baseurl }}/resources/2026-12-04/in-silico-deletion-wide.png"
            style="max-width: 100%; height: auto;">
    </a>
</p>

We discover that many black-box models of RNA splicing are incorporating information about the reading frame, a different stage in the gene expression process, not available to the splicing machinery. We develop several metrics to quantify the extent of this confound, and confirm that it harms performance on real, off-distribution data.

### <a href="https://arxiv.org/abs/2501.02825" style="text-decoration: none; color: inherit;">Randomly Sampled Languages for LLM ICL Evaluation</a>

**K. Gupta**, K. Sanders, A. Solar-Lezama. *"Randomly Sampled Language Reasoning Problems Elucidate Limitations of In-Context Learning."* International Conference on Neuro-symbolic Systems (2026).

<p>
    <a href="https://arxiv.org/abs/2501.02825" style="text-decoration: none; color: inherit;">
        <img alt="Randomly sampled languages in LLM ICL results figure" src="{{ site.baseurl }}/resources/2026-12-04/sequence_completion_vs_transducer.png"
            style="max-width: 100%; height: auto;">
    </a>
</p>

We demonstrate that even relatively sophisticated LLMs in a pure-ICL setting perform poorly on next-token-prediction tasks
involving randomly sampled regular languages, when not given the structure of the language. We conclude that LLMs' impressive
capabilities lie somewhere other than a generalized ability to pick up on patterns in sequences.

### <a href="https://openreview.net/pdf?id=yfBs0GQxx9" style="text-decoration: none; color: inherit;">Sparling</a>

**K. Gupta**, O. Bastani, A. Solar-Lezama. *"Sparling: End-to-End Spatial Concept Learning via Extremely Sparse Activations."* The Fourteenth International Conference on Learning Representations (2026).

<p>
    <a href="https://openreview.net/pdf?id=yfBs0GQxx9" style="text-decoration: none; color: inherit;">
        <img alt="Sparling figure" src="{{ site.baseurl }}/resources/2026-04-13/top-figure-nobackground.png"
            style="max-width: 100%; height: auto;">
    </a>
</p>

We prove it is possible to identify an extremely sparse intermediate latent variable with only end-to-end
supervision, and introduce Sparling, an extreme activation sparsity layer and optimization algorithm that can learn such
a latent variable.

### <a href="https://link.springer.com/article/10.1186/s13059-023-03162-x" style="text-decoration: none; color: inherit;">Sparse Adjusted Motifs</a>

**K. Gupta**, C. Yang, K. McCue, O. Bastani, P. A. Sharp, C. B. Burge, A. Solar-Lezama. *"Improved modeling of RNA-binding protein motifs in an interpretable neural model of RNA splicing."* Genome Biology 25.1 (2024): 23.

<p>
    <a href="https://link.springer.com/article/10.1186/s13059-023-03162-x" style="text-decoration: none; color: inherit;">
        <img alt="Sparse Adjusted Motif figure" src="{{ site.baseurl }}/resources/2026-04-13/intro-wide-no-background.png"
            style="max-width: 100%; height: auto;">
    </a>
</p>

We introduce a new model of RNA splicing that refines predictions of RNA-protein binding, a known intermediate step variable in the splicing process, by training on end-to-end splicing data. We validate that our model is superior to an unadjusted one in prediction of the intermediate as well as a causal counterfactual prediction task.


## Links

Github: [kavigupta][1]

Google Scholar: [Kavi Gupta][2]

## Personal Projects

[Urban Stats](https://urbanstats.org/): database of various statistics related to density, housing, race, transportation, elections, and climate change in the United States for a variety of regions; as well as density globally.

[Visiting Every MBTA station](https://youtu.be/vdNgFHqidnY?si=t7gTPnydFmxxsl4d): I visited every station! I'm also trying to 100% Cambridge on foot.

[1]: https://github.com/kavigupta
[2]: https://scholar.google.com/citations?user=OqL9swoAAAAJ&hl=en&oi=sra