% Compatibility help for S3 methods provided by infercalcR.
\name{update.classification_spec}
\alias{update.classification_spec}
\title{Update a classification specification}

\details{
Call \code{stats::update(object, ...)}. The method supplied by
\pkg{infercalcR} accepts the following arguments:
\describe{
\item{object}{A \code{classification_spec}.}

\item{...}{Not used.}

\item{rule, cutoff}{A new operating rule (see \code{\link[=cutoff_rule]{cutoff_rule()}}) or a new
manual cutoff (which keeps the declared selection data).}

\item{prevalence, prevalence_source, sampling}{New prevalence settings; use
\code{prevalence = NA} to return to the observed prevalence.}

\item{theory}{For theoretical models: a list with any of \code{auc}, \code{sigma},
\code{n_total}.}

\item{evaluation_split}{New evaluation split for all models.}

\item{uncertainty}{New settings from \code{\link[=classification_uncertainty]{classification_uncertainty()}}.}
}
}
\value{
A new \code{classification_spec}.
}
\description{
Specifications are immutable; \code{update()} builds a new, fully validated
specification. For a theoretical model, changing \code{auc} or \code{sigma} keeps the
numerical cutoff unchanged.
}
\examples{
th <- classification_spec(theory = list(auc = 0.8, sigma = 1), cutoff = 1.2, prevalence = 0.1)
th2 <- update(th, theory = list(auc = 0.9))
th2$operating_rule$score_cutoff
}
\seealso{
\itemize{
\item \code{\link[=classification_spec]{classification_spec()}}
\item \code{\link[=evaluate_cutoff]{evaluate_cutoff()}}
\item \code{\link[=plot_classification]{plot_classification()}}
}
}
\concept{classification}
\note{Call the public \code{stats::update()} generic. Its method for \code{classification_spec} is provided and registered by \pkg{infercalcR}, which is loaded with this package.}
