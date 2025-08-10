import React, { Component, PropTypes } from "react";
import { connect } from "react-redux";
import Card from "./Card";
import "./Table.css";

class Table extends Component {
  static propTypes = {
    name: PropTypes.string.isRequired,
  };

  renderSeat(position, player) {
    const seatClass = `seat seat-${position}`;
    const isEmpty = !player || player.isOpen !== false;
    const playerName = isEmpty
      ? `Seat ${position}`
      : player.name || `Player ${position}`;

    return (
      <div key={position} className={seatClass}>
        <div
          className={`player-name ${isEmpty ? "empty-seat" : "occupied-seat"}`}
        >
          {playerName}
        </div>
        <div className="player-cards">{/* Placeholder for cards */}</div>
      </div>
    );
  }

  renderPlayArea() {
    return (
      <div className="play-area">
        <div className="played-cards">
          {/* Cards played in the current trick will go here */}
        </div>
      </div>
    );
  }

  render() {
    const { table, south, west, north, east } = this.props;

    return (
      <div className="table-container">
        <div className="table-layout">
          {this.renderSeat("north", north)}
          <div className="middle-row">
            {this.renderSeat("west", west)}
            {this.renderPlayArea()}
            {this.renderSeat("east", east)}
          </div>
          {this.renderSeat("south", south)}
        </div>
        <div className="hand-area">
          <div className="player-hand">
            {/* Connected player's hand will go here */}
          </div>
        </div>
      </div>
    );
  }
}

function mapStateToProps(state) {
  return {
    table: state.table,
    south: state.south,
    west: state.west,
    north: state.north,
    east: state.east,
  };
}

export default connect(mapStateToProps)(Table);
