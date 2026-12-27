import os
import json
import psycopg2
import requests
from dotenv import load_dotenv
from psycopg2.extras import execute_values

load_dotenv(".Renviron")
load_dotenv("rshiny/.Renviron")

def get_token():
    """Exchange client credentials for an OAuth token."""
    response = requests.post(
        "https://id.twitch.tv/oauth2/token",
        data={
            "client_id": os.environ["TWITCH_CLIENT_ID"],
            "client_secret": os.environ["TWITCH_CLIENT_SECRET"],
            "grant_type": "client_credentials",
        },
        timeout=30,
    )
    response.raise_for_status()
    return response.json()["access_token"]


def fetch_top_streams(token):
    """Get the 100 live streams with the most viewers."""
    response = requests.get(
        "https://api.twitch.tv/helix/streams",
        headers={
            "Authorization": f"Bearer {token}",
            "Client-Id": os.environ["TWITCH_CLIENT_ID"],
        },
        params={"first": 100},
        timeout=30,
    )
    response.raise_for_status()
    return response.json()["data"]


def store_streams(streams):
    """Add one row per stream for this check."""
    rows = [
        (
            s["id"], s["user_id"], s["user_name"], s["game_id"], s["game_name"],
            s["title"], s["viewer_count"], s["started_at"], s["language"],
            json.dumps(s.get("tags") or [], ensure_ascii=False), s["is_mature"],
        )
        for s in streams
    ]
    conn = psycopg2.connect(
        host=os.environ["PGHOST"],
        port=os.environ["PGPORT"],
        dbname=os.environ["PGDATABASE"],
        user=os.environ["PGUSER"],
        password=os.environ["PGPASSWORD"],
        sslmode="require",
    )
    try:
        with conn, conn.cursor() as cursor:
            execute_values(
                cursor,
                """
                INSERT INTO public.twitch_streams (
                    stream_id, user_id, user_name, game_id, game_name,
                    title, viewer_count, started_at, language, tags, is_mature
                ) VALUES %s
                ON CONFLICT (stream_id, captured_at) DO NOTHING
                """,
                rows,
            )
    finally:
        conn.close()


if __name__ == "__main__":
    top_streams = fetch_top_streams(get_token())
    store_streams(top_streams)
    print(f"Saved {len(top_streams)} streams")
