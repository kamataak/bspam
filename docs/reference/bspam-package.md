# bspam: Speed-Accuracy Psychometric Modeling for Binomial Count Outcome Data

The bspam package provides tools for fitting and scoring speed-accuracy
psychometric models for repeatedly measured binomial count outcome data.
The model jointly represents accuracy and completion time through latent
person-level accuracy and speed components.

The package supports model calibration and person scoring using Monte
Carlo EM and Bayesian approaches. It also includes functionality for
oral reading fluency (ORF) applications, including model-based WCPM
estimation, testlet models for sentence-level data, censoring-aware
scoring, descriptive summaries, and interactive visualizations.

Most users will interact with
[`prep`](https://kamataak.github.io/bspam/reference/prep.md),
[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md),
[`scoring`](https://kamataak.github.io/bspam/reference/scoring.md), and
the associated summary and plotting methods.

Provides functions to fit speed-accuracy psychometric models for
binomial count outcome data. The models jointly represent accuracy and
response time and can be used for model-based calibration and scoring of
oral reading fluency (ORF) assessment data. The methods are based on
Potgieter, Kamata and Kara (2017)
[doi:10.48550/arXiv.1705.10446](https://doi.org/10.48550/arXiv.1705.10446)
and Kara, Kamata, Potgieter and Nese (2020)
[doi:10.1177/0013164419900208](https://doi.org/10.1177/0013164419900208)
.

## References

Potgieter, C. J., Kamata, A., & Kara, Y. (2017). An EM algorithm for
estimating an oral reading speed and accuracy model. *arXiv preprint
arXiv:1705.10446*. <https://arxiv.org/abs/1705.10446>

Kara, Y., Kamata, A., Potgieter, C. J., & Nese, J. F. T. (2020).
Estimating model-based oral reading fluency: A Bayesian approach with a
binomial-lognormal joint latent model. *Educational and Psychological
Measurement, 80*(5), 847-869.
[doi:10.1177/0013164419900208](https://doi.org/10.1177/0013164419900208)

## See also

Useful links:

- <https://kamataak.github.io/bspam/>

- <https://github.com/kamataak/bspam>

- Report bugs at <https://github.com/kamataak/bspam/issues>

## Author

Kuo Wang \<wangkuo@nifty.com\>

Akihito Kamata \<akamata@smu.edu\>

Cornelis J. Potgieter \<c.potgieter@tcu.edu\>

Joseph F. T. Nese \<jnese@uoregon.edu\>

Yusuf Kara \<ykara@mail.smu.edu\>

Sarunya Somsong \<sarunya.ss@hotmail.com\>

Xin Qiao \<xqiao@usf.edu\>

**Maintainer**: Kuo Wang <wangkuo@nifty.com>
([ORCID](https://orcid.org/0000-0002-4925-0591))

Authors:

- Akihito Kamata <akamata@smu.edu>
  ([ORCID](https://orcid.org/0000-0001-9570-1464)) \[contributor\]

- Cornelis J. Potgieter <c.potgieter@tcu.edu>
  ([ORCID](https://orcid.org/0000-0002-1995-6817))

- Joseph F. T. Nese <jnese@uoregon.edu>
  ([ORCID](https://orcid.org/0000-0002-9878-7395))

- Yusuf Kara <ykara@mail.smu.edu>
  ([ORCID](https://orcid.org/0000-0003-0691-0630))

- Sarunya Somsong <sarunya.ss@hotmail.com>
  ([ORCID](https://orcid.org/0000-0002-4974-7346))

- Xin Qiao <xqiao@usf.edu>
  ([ORCID](https://orcid.org/0000-0002-3248-7859))
