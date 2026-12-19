#!/usr/bin/env -S uv run

# /// script
# requires-python = ">=3.13"
# dependencies = [
#     "requests>=2.34.2",
# ]
# ///

# An AI model runner tool using llama-cpp
#
# Start a server with `ai --start-server`, then use the commands to run one-off jobs.

import argparse
import os
import requests
import subprocess
import sys
import time

# Path to the model used must be found as environment variable.
DEFAULT_AI_MODEL = os.environ.get("DEFAULT_AI_MODEL") or sys.exit("Error: DEFAULT_AI_MODEL environment variable is not set.")

SERVER_PORT = "9931"

def check_server_running():
    try:
        response = requests.get(f"http://localhost:{SERVER_PORT}/health")
        return response.status_code == 200
    except requests.ConnectionError:
        return False

def start_server():
    if check_server_running():
        print("Server is already running.", file=sys.stderr)
        return

    # Start the llama server in the background
    subprocess.Popen(
            ["llama-server", "--model", DEFAULT_AI_MODEL, "--port", SERVER_PORT],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    print("Starting server...", file=sys.stderr)

    # Wait for the server to start
    for _ in range(30):
        if check_server_running():
            print(f"Server started at http://localhost:{SERVER_PORT}/.", file=sys.stderr)
            return
        time.sleep(1)

    print("Failed to start server.", file=sys.stderr)

def stop_server():
    if not check_server_running():
        print("Server is not running.", file=sys.stderr)
        return

    # Kill the llama-server process
    subprocess.run(["pkill", "-f", "llama-server"])
    # Wait for the server to stop
    for _ in range(30):
        if not check_server_running():
            print("Server stopped.", file=sys.stderr)
            return
        time.sleep(1)
    print("Failed to stop server.", file=sys.stderr)

def send_to_server(command):
    """Tries to do a task on the llama server. Raises an error if it fails."""
    response = requests.post(
        f"http://localhost:{SERVER_PORT}/v1/chat/completions",
        json={
            "messages": [{"role": "user", "content": command}],
            "stream": False,
        },
        timeout=600,
    )
    response.raise_for_status()
    return response.json()["choices"][0]["message"]["content"]

def send_to_cli(command):
    """Runs a one-shot llama-cli command and returns the output."""
    result = subprocess.run(
            ["llama-cli", "--single-turn", "-o", "/dev/stdout", "--no-display-prompt",
             "--model", DEFAULT_AI_MODEL, "--prompt", command],
            capture_output=True, text=True)
    if result.returncode != 0:
        raise RuntimeError("CLI error: %s" % result.stderr)
    return result.stdout

def main():
    parser = argparse.ArgumentParser(description="AI model runner tool using llama-cpp.")
    parser.add_argument("--start-server", action="store_true", help="Start the llama server.")
    # In these arguments, action="store_true" means that if the flag is present, the value will be True; otherwise, it will be False.
    parser.add_argument("--stop-server", action="store_true", help="Stop the llama server.")
    parser.add_argument("--task", nargs=argparse.REMAINDER, help="Send a task with input from stdin to the AI server or CLI.")
    parser.add_argument("--pipe", nargs=argparse.REMAINDER, help="Process stdin input with CLI command, for cases where you directly replace the input with the output.")
    parser.add_argument("command", nargs=argparse.REMAINDER, help="Command to send to the AI server or CLI.")

    args = parser.parse_args()
    echo_input = False

    if args.start_server:
        start_server()
        return

    if args.stop_server:
        stop_server()
        return

    if args.task or args.pipe:
        command = " ".join(args.task)
        stdin_input = sys.stdin.read()
        full_command = ""
        if args.pipe:
            full_command += \
'''You are doing an automated conversion task on an input. Apply the following task to the input after it to the best of your ability. Do not add any additional commentary or explanation. Only output the result of the task.

'''
        full_command = f"{command}\n\n```\n{stdin_input.strip()}\n```"
    else:
        command = " ".join(args.command).strip()
        full_command = command

    # If there was no command provided from CLI, read it from stdin.
    if not full_command:
        # Stdin mode is chat-like, echo back the input as well, you can accumulate stuff.
        echo_input = True
        full_command = sys.stdin.read().strip()

    output = None
    if check_server_running():
        try:
            output = send_to_server(full_command)
        except RuntimeError as e:
            print(e, file=sys.stderr)
            sys.exit(1)
    else:
        print("Warning: Server is not running. Running one-shot CLI command. This can be slow.", file=sys.stderr)
        try:
            output = send_to_cli(full_command)
        except RuntimeError as e:
            print(e, file=sys.stderr)
            sys.exit(1)

    # Paste the input
    if echo_input:
        print(full_command)
    print(output)

if __name__ == "__main__":
    main()
