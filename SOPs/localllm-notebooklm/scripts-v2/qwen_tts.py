"""Synthesize a UTF-8 text file with Alibaba Cloud Model Studio."""

import argparse
import json
import os
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
import wave
from http.client import HTTPSConnection, HTTPException
from pathlib import Path
from urllib.error import URLError
from urllib.parse import urlsplit
from urllib.request import urlopen

PLUS_MODEL = "qwen-audio-3.1-tts-plus"
FLASH_MODEL = "qwen3-tts-flash"
VOICES = {PLUS_MODEL: "xunanchuan_v3.1", FLASH_MODEL: "Ethan"}
SAMPLE_RATE = 24000
CHUNK_SIZE = 480
REGIONS = {
    "cn-beijing": "dashscope.aliyuncs.com",
    "ap-southeast-1": "dashscope-intl.aliyuncs.com",
}
ENV_FILE = Path(__file__).resolve().parents[1] / ".env"


def setting(name):
    if name in os.environ:
        return os.environ[name].strip()
    if ENV_FILE.is_file():
        for line in ENV_FILE.read_text(encoding="utf-8").splitlines():
            key, _, value = line.strip().removeprefix("export ").partition("=")
            if key.strip() == name:
                values = shlex.split(value, comments=True)
                return values[0] if values else ""
    return ""


def split_text(text):
    chunks = []
    current = ""
    for paragraph in re.split(r"\n\s*\n", text.strip()):
        while len(paragraph) > CHUNK_SIZE:
            boundaries = list(re.finditer(r'[。！？；!?][”’」』）]*|\.\s+', paragraph[:CHUNK_SIZE]))
            if not boundaries:
                raise ValueError(f"有一处连续 {CHUNK_SIZE} 字符内没有句末标点，无法自然分段")
            end = boundaries[-1].end()
            if current:
                chunks.append(current)
                current = ""
            chunks.append(paragraph[:end].rstrip())
            paragraph = paragraph[end:].lstrip()
        if paragraph:
            combined = "\n\n".join((current, paragraph)) if current else paragraph
            if len(combined) > CHUNK_SIZE:
                chunks.append(current)
                current = paragraph
            else:
                current = combined
    if current:
        chunks.append(current)
    return chunks


def synthesize(host, api_key, model, voice, text, destination):
    inputs = {"text": text, "voice": voice}
    if model == FLASH_MODEL:
        path = "/api/v1/services/aigc/multimodal-generation/generation"
        inputs["language_type"] = "Auto"
    else:
        path = "/api/v1/services/audio/tts/SpeechSynthesizer"
        inputs.update(format="wav", sample_rate=SAMPLE_RATE)
    body = json.dumps({"model": model, "input": inputs}, ensure_ascii=False).encode("utf-8")
    connection = HTTPSConnection(host, timeout=240)
    try:
        connection.request("POST", path, body=body, headers={
            "Authorization": f"Bearer {api_key}",
            "Content-Type": "application/json",
        })
        response = connection.getresponse()
        try:
            data = json.load(response)
        except ValueError:
            raise RuntimeError(f"百炼返回 HTTP {response.status}，响应不是 JSON") from None
        if response.status != 200 or data.get("code"):
            code = data.get("code", "UnknownError")
            request_id = data.get("request_id", "未知")
            raise RuntimeError(f"百炼 HTTP {response.status} {code}，请求 ID {request_id}")
    finally:
        connection.close()

    result = data.get("output", {})
    audio_url = urlsplit(result.get("audio", {}).get("url", ""))
    if result.get("finish_reason") != "stop" or audio_url.scheme not in {"http", "https"}:
        raise RuntimeError("百炼未返回已完成任务的音频地址")
    try:
        # The signed OSS URL works over HTTPS even when the response uses HTTP.
        with urlopen(audio_url._replace(scheme="https").geturl(), timeout=120) as audio:
            destination.write_bytes(audio.read())
    except (URLError, OSError, HTTPException):
        raise RuntimeError("下载百炼生成的音频失败") from None
    with wave.open(str(destination), "rb") as audio:
        if audio.getframerate() != SAMPLE_RATE or not audio.readframes(1):
            raise RuntimeError("百炼返回的 WAV 采样率或时长异常")
    return data.get("usage", {}).get("characters", 0)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("input", type=Path, help="UTF-8 text file")
    parser.add_argument("output", type=Path, help="Destination MP3")
    parser.add_argument("--model", choices=VOICES, default=PLUS_MODEL)
    parser.add_argument("--voice", help="System voice for the selected model")
    parser.add_argument("--region", choices=REGIONS, default="cn-beijing")
    parser.add_argument("--workspace", default=setting("SFM_WORKSPACE_ID"))
    parser.add_argument("--dry-run", action="store_true", help="Check the text without calling Bailian")
    args = parser.parse_args()

    chunks = split_text(args.input.read_text(encoding="utf-8-sig"))
    if not chunks:
        parser.error("输入文本为空")
    voice = args.voice or VOICES[args.model]
    print(f"{args.model} / {voice} / {len(chunks)} 段", flush=True)
    if args.dry_run:
        print("每段字符数", *(len(chunk) for chunk in chunks))
        return
    if args.output.suffix.lower() != ".mp3":
        parser.error("输出文件需要使用 .mp3 扩展名")
    if args.output.exists():
        parser.error("输出文件已存在，请选择另一个路径")
    api_key = setting("DASHSCOPE_API_KEY")
    if not api_key:
        parser.error("请在环境变量或仓库根目录的 .env 中设置 DASHSCOPE_API_KEY")
    if args.workspace and not re.fullmatch(r"[a-zA-Z0-9-]+", args.workspace):
        parser.error("业务空间 ID 格式无效")
    host = (f"{args.workspace}.{args.region}.maas.aliyuncs.com"
            if args.workspace else REGIONS[args.region])
    if not shutil.which("ffmpeg"):
        parser.error("请安装 FFmpeg 并将其加入 PATH")

    args.output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=args.output.parent) as directory:
        work = Path(directory)
        usage = 0
        parts = []
        for number, chunk in enumerate(chunks, 1):
            print(f"合成 {number}/{len(chunks)}（{len(chunk)} 字符）", flush=True)
            part = work / f"{number:04d}.wav"
            usage += synthesize(host, api_key, args.model, voice, chunk, part)
            parts.append(f"file '{part.name}'\n")
        playlist = work / "parts.txt"
        playlist.write_text("".join(parts), encoding="utf-8")
        audio = work / "output.mp3"
        subprocess.run([
            "ffmpeg", "-hide_banner", "-loglevel", "error", "-f", "concat",
            "-i", str(playlist), "-c:a", "libmp3lame", "-q:a", "2", str(audio),
        ], check=True)
        os.link(audio, args.output)
    print(f"已保存 {args.output}，百炼报告计费字符数 {usage}")


if __name__ == "__main__":
    try:
        main()
    except (RuntimeError, OSError, HTTPException, ValueError, EOFError, wave.Error,
            subprocess.CalledProcessError) as error:
        print(error, file=sys.stderr)
        sys.exit(1)
