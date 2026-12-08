#!/bin/bash
set -e

echo "Running entrypoint for Clojure Dependabot..."

# Unsafe decision to fix https://github.com/actions/runner/issues/2033
# Set before any git command on the workspace: without it, git refuses to
# read the repository, which the container user does not own.
git config --global --add safe.directory "$GITHUB_WORKSPACE"

if [[ -n "$GIT_DEPS_TOKEN" ]]; then
    echo "Routing private git deps over HTTPS with GIT_DEPS_TOKEN..."
    # deps.edn keeps the ssh form of the URLs so that developers resolve them
    # with the credential they already clone with. Here, fetch them over HTTPS
    # with the provided token instead. The repository under scan must be
    # checked out over HTTPS, or the rewrite would also capture its origin,
    # and the pushes of update branches would go through a token that can
    # neither see nor write to it.
    owner="${GITHUB_REPOSITORY%%/*}"
    origin=$(git -C "$GITHUB_WORKSPACE" remote get-url origin)
    if [[ "$origin" == "git@github.com:${owner}/"* ]]; then
        echo "::error::${GITHUB_REPOSITORY} is checked out over SSH ($origin)." \
             "Check it out over HTTPS (actions/checkout without ssh-key) to use GIT_DEPS_TOKEN."
        exit 1
    fi
    git config --global \
        url."https://x-access-token:${GIT_DEPS_TOKEN}@github.com/${owner}/".insteadOf \
        "git@github.com:${owner}/"
elif [[ -n "$SERVICE_ACCOUNT_PRIVATE_KEY" ]]; then
    echo "Setting up SSH keys..."

    # Ensure .ssh directory exists
    mkdir -p /root/.ssh

    # Add SSH private key from environment variables (GitHub Actions Secrets)
    echo "$SERVICE_ACCOUNT_PRIVATE_KEY" > /root/.ssh/id_rsa
    chmod 600 /root/.ssh/id_rsa

    # Add GitHub to known hosts
    ssh-keyscan -p 443 ssh.github.com >> /root/.ssh/known_hosts

    cat <<EOF > /root/.ssh/config
Host github.com
  IdentityFile /root/.ssh/id_rsa
  StrictHostKeyChecking no
EOF

    chmod 600 /root/.ssh/config
fi

git config --global user.email "github-actions[bot] <41898282+github-actions[bot]@users.noreply.github.com>"
git config --global user.name "github-actions[bot]"
if [[ "$INPUT_VERBOSE" == true ]]; then
    echo "Running local_dependency.sh"
fi
chmod +x /local_dependency.sh
/local_dependency.sh
if [[ "$INPUT_VERBOSE" == true ]]; then
    echo "Running scanner.sh"
fi
chmod +x /scanner.sh
/scanner.sh project.clj
/scanner.sh deps.edn
if [[ "$INPUT_VERBOSE" == true ]]; then
    echo "Running dependabot_alerts.sh"
fi
chmod +x /dependabot_alerts.sh
/dependabot_alerts.sh
if [[ "$INPUT_VERBOSE" == true ]]; then
    echo "Running alerts_summary.sh"
fi
chmod +x /alerts_summary.sh
/alerts_summary.sh project.clj
/alerts_summary.sh deps.edn
if [[ "$INPUT_VERBOSE" == true ]]; then
    echo "Running antq.sh"
fi
chmod +x /antq.sh
/antq.sh project.clj
/antq.sh deps.edn
