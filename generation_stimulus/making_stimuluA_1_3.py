import cv2
import mediapipe as mp
import numpy as np
import pygame
import os
from pydub import AudioSegment
import ffmpeg

# --- 音の初期化 ---
pygame.mixer.init()
sound_file = "gou1.wav"
base_sound = AudioSegment.from_file(sound_file)

# --- MediaPipe初期化 ---
mp_pose = mp.solutions.pose
pose = mp_pose.Pose(min_detection_confidence=0.5, min_tracking_confidence=0.5)

# --- 動画読み込み ---
input_video = "A_1.mp4"
cap = cv2.VideoCapture(input_video)

# --- 動画書き出し設定 ---
fourcc = cv2.VideoWriter_fourcc(*'mp4v')
fps = cap.get(cv2.CAP_PROP_FPS)
width = int(cap.get(cv2.CAP_PROP_FRAME_WIDTH))
height = int(cap.get(cv2.CAP_PROP_FRAME_HEIGHT))
temp_video = "temp_video.mp4"
out = cv2.VideoWriter(temp_video, fourcc, fps, (width, height))

# --- 動作検出用変数 ---
prev_dist = {"RIGHT": None, "LEFT": None}
prev_time = None
velocity_threshold = 1.087  # 判定閾値（元コードのまま）
last_sound_time = 0
ready_to_play = {"RIGHT": False, "LEFT": False}

# --- 音量ブーストイベント（音が大きくなる時刻） ---
volume_events = []

print("🎬 動画処理開始…")

while cap.isOpened():
    ret, frame = cap.read()
    if not ret:
        break

    # --- 映像上下反転（元コード通り） ---
    frame = cv2.flip(frame, 0)

    # --- MediaPipe Pose ---
    image = cv2.cvtColor(frame, cv2.COLOR_BGR2RGB)
    image.flags.writeable = False
    results = pose.process(image)
    image.flags.writeable = True
    image = cv2.cvtColor(image, cv2.COLOR_RGB2BGR)

    current_time = cap.get(cv2.CAP_PROP_POS_MSEC) / 1000
    play_sound = False

    if results.pose_landmarks:
        for side in ["RIGHT", "LEFT"]:
            wrist_id = mp_pose.PoseLandmark.RIGHT_WRIST if side == "RIGHT" else mp_pose.PoseLandmark.LEFT_WRIST
            shoulder_id = mp_pose.PoseLandmark.RIGHT_SHOULDER if side == "RIGHT" else mp_pose.PoseLandmark.LEFT_SHOULDER

            wrist = results.pose_landmarks.landmark[wrist_id]
            shoulder = results.pose_landmarks.landmark[shoulder_id]

            # 手首と肩の距離（元コード通り）
            dist = np.sqrt((wrist.x - shoulder.x)**2 + (wrist.y - shoulder.y)**2)

            # ベロシティ計算
            if prev_dist[side] is not None and prev_time is not None:
                dt = current_time - prev_time
                if dt > 0:
                    velocity = (dist - prev_dist[side]) / dt

                    if velocity > velocity_threshold:
                        ready_to_play[side] = True

                    if ready_to_play[side] and velocity <= 0:
                        play_sound = True
                        ready_to_play[side] = False

            prev_dist[side] = dist

        prev_time = current_time

    # --- 音量ブースト記録（音は鳴らさない） ---
    if play_sound:
        print(f"🔊 音量アップイベント: {current_time:.2f}s")
        volume_events.append(current_time)
        last_sound_time = current_time

    # --- 映像書き出し ---
    out.write(image)

    # プレビュー
    cv2.imshow("Motion Volume Boost", image)
    if cv2.waitKey(1) & 0xFF == ord('q'):
        break

# --- 後処理 ---
cap.release()
out.release()
cv2.destroyAllWindows()
pose.close()

print("📄 一時動画作成完了:", temp_video)

# =========================================================
#    音声合成（叩いた瞬間だけ音量が上がる）
# =========================================================

total_ms = int(current_time * 1000)
sound_len = len(base_sound)

# --- 動画全体に元の音をループ ---
audio_track = AudioSegment.silent(duration=total_ms)

for t in range(0, total_ms, sound_len):
    audio_track = audio_track.overlay(base_sound, position=t)

# --- 強調（叩く瞬間は +6dB / 80ms） ---
boost_db = 30
boost_duration = 80  # ms

#boosted_part = (base_sound + boost_db)[:boost_duration]
# フェードイン付きのブースト音
boosted_part = (base_sound[:boost_duration] + boost_db).fade_in(boost_duration)


for t in volume_events:
    audio_track = audio_track.overlay(boosted_part, position=int(t*1000))

temp_audio = "temp_audio.wav"
audio_track.export(temp_audio, format="wav")

# --- 映像 + 音声マージ ---
final_video = "output_with_sound_A_1_3.mp4"

ffmpeg.input(temp_video).output(
    ffmpeg.input(temp_audio),
    final_video,
    vcodec="copy",
    acodec="aac",
    strict="experimental"
).run(overwrite_output=True)

print("🎉 出力完了:", final_video)

os.remove(temp_video)
os.remove(temp_audio)

