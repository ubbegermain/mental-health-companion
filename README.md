# Mental Health Companion

A mobile app providing guided meditations, journaling, and stress management tools built with Clarity smart contracts on Stacks. Two standalone contracts manage mood tracking and AI-driven therapeutic conversations.

## Overview

- mood-tracker: Log emotions, track patterns, and provide insights over time
- therapy-bot: AI-driven conversations for emotional support and guidance

No cross-contract calls. Each module operates independently for privacy and security.

## Features

- Daily mood logging with detailed emotion tracking
- Pattern recognition and mental health insights
- AI-powered therapeutic conversations
- Stress management tools and recommendations
- Progress tracking and wellness metrics
- Privacy-focused emotional support

## Project Structure

- Clarinet.toml: Configuration
- contracts/: Clarity smart contracts (on development branch)
- tests/: Test scaffolding
- settings/: Network configurations

## Branching Strategy

- main: Project initialization and README
- development: Active contract development

## Development

Prerequisites: Node.js, Clarinet, GitHub CLI

Commands:
- npm install
- clarinet check

## Contracts

- mood-tracker.clar: Mood logging and emotional pattern analysis
- therapy-bot.clar: AI conversations and emotional support system

License: MIT