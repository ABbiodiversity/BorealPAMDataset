"""Clip downloaded recordings to three minutes without changing format."""

import csv
import shutil
import subprocess
from pathlib import Path

from tqdm import tqdm


# Paths and settings
DATASET_GROUP = "kfn"

CANAVIAN_DIR = Path(r"G:\Shared drives\ABMI_Acoustics\Datasets\CanAvian Dataset")
DATA_DIR = CANAVIAN_DIR / "Data"
PIPELINE_DIR = CANAVIAN_DIR / "BorealPAMDataset"
INPUT_DIR = PIPELINE_DIR / "audio" / "raw"
if DATASET_GROUP == "kfn":
    INPUT_DIR = INPUT_DIR / "kfn"
LOG_DIR = PIPELINE_DIR / "audio"
REPOSITORY_DIR = CANAVIAN_DIR / "Dataset"
OUTPUT_DIR = REPOSITORY_DIR / "recordings_3min"

CLIP_LENGTH = 180.0


def find_ffmpeg_tool(name):
    executable = shutil.which(name)
    if executable:
        return executable

    winget_root = (
        Path.home() / "AppData" / "Local" / "Microsoft" / "WinGet" / "Packages"
    )
    matches = sorted(
        winget_root.glob(f"Gyan.FFmpeg_*/ffmpeg-*/bin/{name}.exe"),
        reverse=True,
    )
    return str(matches[0]) if matches else None


FFMPEG = find_ffmpeg_tool("ffmpeg")
FFPROBE = find_ffmpeg_tool("ffprobe")

RECURSIVE = True
SKIP_EXISTING = True

if FFMPEG is None or FFPROBE is None:
    raise RuntimeError(
        "FFmpeg and ffprobe are required. Install FFmpeg and add its bin "
        "folder to PATH, or replace FFMPEG and FFPROBE above with their "
        "full executable paths."
    )


def get_duration(path):
    command = [
        FFPROBE,
        "-v", "error",
        "-show_entries", "format=duration",
        "-of", "default=noprint_wrappers=1:nokey=1",
        str(path),
    ]

    try:
        result = subprocess.run(
            command,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        return float(result.stdout.strip())
    except Exception:
        return None


def clip_audio(input_path, output_path, clip_length):
    codec = "copy" if input_path.suffix.lower() == ".mp3" else "flac"

    command = [
        FFMPEG,
        "-hide_banner",
        "-loglevel", "error",
        "-nostdin",
        "-y",
        "-ss", "0",
        "-t", str(int(clip_length)),
        "-i", str(input_path),
        "-map", "0:a:0",
        "-c:a", codec,
        str(output_path),
    ]

    try:
        subprocess.run(
            command,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        return True, None
    except subprocess.CalledProcessError as error:
        return False, error.stderr.decode("utf-8", errors="ignore")
    except Exception as error:
        return False, str(error)


OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
LOG_DIR.mkdir(parents=True, exist_ok=True)

search_pattern = INPUT_DIR.rglob("*") if RECURSIVE else INPUT_DIR.iterdir()

audio_files = sorted(
    path
    for path in search_pattern
    if path.is_file()
    and path.suffix.lower() in {".mp3", ".flac"}
    and OUTPUT_DIR not in path.parents
)

print(f"Input directory:  {INPUT_DIR}")
print(f"Output directory: {OUTPUT_DIR}")
print(f"Audio files found: {len(audio_files)}")


log = []

for input_path in tqdm(audio_files, desc="Processing audio files", unit="file"):
    relative_path = input_path.relative_to(INPUT_DIR)

    # The selected recording names are unique, so the subset folders used for
    # downloading are not retained in the dataset repository.
    output_path = OUTPUT_DIR / input_path.name

    # Skip files already processed.
    if SKIP_EXISTING and output_path.exists():
        log.append((str(relative_path), "skipped_existing", ""))
        continue

    duration = get_duration(input_path)

    if duration is None:
        log.append((str(relative_path), "error", "ffprobe_failed"))
        continue

    # Files at or below 180 seconds can be copied directly.
    if duration <= CLIP_LENGTH:
        shutil.copy2(input_path, output_path)
        log.append((str(relative_path), "copied_short", duration))
        continue

    # Longer files retain their original MP3 or FLAC format.
    ok, error = clip_audio(input_path, output_path, CLIP_LENGTH)

    if ok:
        new_duration = get_duration(output_path)
        action = f"clipped_{input_path.suffix.lower().lstrip('.')}"
        log.append((str(relative_path), action, new_duration))
    else:
        log.append((str(relative_path), "failed", error))


log_name = (
    "audio_processing_log_kfn.csv"
    if DATASET_GROUP == "kfn"
    else "audio_processing_log.csv"
)
log_path = LOG_DIR / log_name

with open(log_path, "w", newline="", encoding="utf-8") as log_file:
    writer = csv.writer(log_file)
    writer.writerow(["file", "status", "detail"])
    writer.writerows(log)

print(f"Done. Log saved to {log_path}")

