# Clone and manage git repositories.

# Show module help.
export def 'main' [] {
  help modules project
}

# Clone a GitHub project or open it if it already exists.
export def --env 'project open' [
  # A repository owner/project shorthand. Defaults to GitHub.
  project_id: string@'nu-complete-projects'
] {
  let project = project parse $project_id
  let clone_destination = project path $project

  if not ($clone_destination | path exists) {
    git clone $project.uri $clone_destination
  }

  cd $clone_destination
}

# Determine where a project should exist on disk.
export def 'project path' [
  project: record
] {
  [
    (project root | path expand)
    ($project.owner | str lowercase)
    $project.repo
  ] | path join
}

# Get the root directory of all projects.
export def 'project root' [
  suggested_root?: string
] {
  $suggested_root
    | default $env.REPO_ROOT?
    | default ~/projects
    | path expand
}

# Parse a project address and return metadata.
export def 'project parse' [
  # URL, SSH address, or owner/repo shorthand.
  project_id: string
] {
  let address = if ($project_id =~ '^[a-z+]+://') {
    parse-url $project_id
  } else if ($project_id =~ '^[^/]+@[^/]+:') {
    parse-ssh $project_id
  } else {
    { host: 'github.com', path: $project_id }
  }

  let segments = $address.path | path split | where $it != '/'
  if ($segments | length) < 2 {
    error make {
      msg: $"Could not parse project ID: ($project_id)"
    }
  }

  let owner = $segments.0
  let repo = $segments.1 | str replace --regex '\.git$' ''

  {
    host: $address.host
    owner: $owner
    repo: $repo
    uri: $"git@($address.host):($owner)/($repo).git"
  }
}

# "https://github.com/owner/repo.git"
# "https://github.com/owner/repo/tree/main/src"
def parse-url [url: string]: nothing -> record<host: string, path: string> {
  $url | url parse | select host path
}

# "git@github.com:owner/repo.git"
def parse-ssh [address: string]: nothing -> record<host: string, path: string> {
  $address | parse '{user}@{host}:{path}' | first | select host path
}

# List all projects.
export def 'project list' [] {
  fd . --type d --max-depth 2 --min-depth 2 (project root)
    | lines
    | each {
      path split
        | last 2
        | { owner: $in.0, repo: $in.1 }
    }
}

def 'nu-complete-projects' [] {
  project list | each { $"($in.owner)/($in.repo)" }
}
