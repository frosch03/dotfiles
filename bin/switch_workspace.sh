#!/usr/bin/env bash

operation=$1
workspace=$2


if [[ $operation == "switch" ]]; then
    monitor_id=$(hyprctl activeworkspace | grep "monitorID" | awk '{print $2}')
    workspace_id=$((monitor_id * 10 + $workspace))
    echo "Finale Operation: $operation to $workspace_id"

    hyprctl dispatch moveworkspacetomonitor $workspace_id $monitor_id;
    hyprctl dispatch workspace $workspace_id;
fi


if [[ $operation == "move" ]]; then
    monitor_id=$(hyprctl activeworkspace | grep "monitorID" | awk '{print $2}')
    workspace_id=$((monitor_id * 10 + $workspace))
    echo "Finale Operation: $operation to $workspace_id"

    hyprctl dispatch moveworkspacetomonitor $workspace_id $monitor_id;
    hyprctl dispatch movetoworkspace $workspace_id;
fi


if [[ $operation == "shift_right" ]]; then
    monitor_id=$(hyprctl activeworkspace | grep "monitorID" | awk '{print $2}')
    workspace=$(( $(hyprctl activeworkspace | grep "workspace ID" | awk '{print $3}') - $(($monitor_id * 10)) ))

    hyprctl dispatch movefocus r
    right_monitor_id=$(hyprctl activeworkspace | grep "monitorID" | awk '{print $2}')    
    right_workspace_id=$(( $(hyprctl activeworkspace | grep "workspace ID" | awk '{print $3}') - $(($right_monitor_id * 10)) ))
    hyprctl dispatch movefocus l

    hyprctl dispatch movecurrentworkspacetomonitor r
    hyprctl dispatch movetoworkspace $(($right_monitor_id * 10 + $right_workspace_id));
    
    hyprctl dispatch movefocus l
    workspace_id=$((monitor_id * 10 + $workspace))
    hyprctl dispatch workspace $workspace_id;
    hyprctl dispatch movefocus r
fi


if [[ $operation == "shift_left" ]]; then
    monitor_id=$(hyprctl activeworkspace | grep "monitorID" | awk '{print $2}')
    workspace=$(( $(hyprctl activeworkspace | grep "workspace ID" | awk '{print $3}') - ($monitor_id * 10) ))

    hyprctl dispatch movefocus l
    left_monitor_id=$(hyprctl activeworkspace | grep "monitorID" | awk '{print $2}')    
    left_workspace_id=$(( $(hyprctl activeworkspace | grep "workspace ID" | awk '{print $3}') - $(($left_monitor_id * 10)) ))
    hyprctl dispatch movefocus r

    hyprctl dispatch movecurrentworkspacetomonitor l
    hyprctl dispatch movetoworkspace $(($left_monitor_id * 10 + $left_workspace_id));

    hyprctl dispatch movefocus r
    workspace_id=$((monitor_id * 10 + $workspace))
    hyprctl dispatch workspace $workspace_id;
    hyprctl dispatch movefocus l
fi
