"""Record a single FVS invocation's status before returning control to Make."""

import subprocess
import sys


STATUS_PREFIX = "FVS process status "


def crashed(returncode: int) -> bool:
    """Recognize POSIX signals and Windows exception statuses."""
    if sys.platform == "win32":
        return (returncode & 0xFFFFFFFF) >= 0xC0000000
    return returncode < 0


if __name__ == "__main__":
    result = subprocess.run(sys.argv[1:])
    # Write on its own line even if a dying program left a partial line.
    print(f"\n{STATUS_PREFIX}{result.returncode}", flush=True)
    sys.exit(1 if crashed(result.returncode) else result.returncode)
