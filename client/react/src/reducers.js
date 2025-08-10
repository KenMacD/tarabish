import { combineReducers } from "redux";
import { WS_MSG } from "./actions";

// TODO: Should just one reducer accept WS_MSG
// and repack the message and resend them?

function screen(state = { name: "login" }, action) {
  switch (action.type) {
    case WS_MSG:
      let msg = action.msg;
      switch (msg.type) {
        case "valid_login":
          return {
            ...state,
            name: "lobby",
          };
        case "table_view_sit":
          return {
            ...state,
            name: "table",
          };
        default:
          break;
      }
      break;
    default:
      break;
  }
  return state;
}

function auth(state = {}, action) {
  switch (action.type) {
    case WS_MSG:
      let msg = action.msg;
      switch (msg.type) {
        case "valid_login":
          return {
            ...state,
            name: msg.name,
          };
        default:
          break;
      }
      break;
    default:
      break;
  }
  return state;
}

function lobby(state = { tableList: [] }, action) {
  switch (action.type) {
    // get-tables, sit, stand...
    case WS_MSG:
      let msg = action.msg;
      switch (msg.type) {
        case "tables":
          return {
            ...state,
            tableList: msg.tables,
          };
        default:
          break;
      }
      break;
    default:
      break;
  }
  return state;
}

function table(state = {}, action) {
  switch (action.type) {
    case WS_MSG:
      let msg = action.msg;
      switch (msg.type) {
        case "table_view_sit":
          return {
            ...state,
            seat: msg.seat,
            tableId: msg.table_view && msg.table_view.tableId,
            seats: (msg.table_view && msg.table_view.seats) || [],
          };
        default:
          break;
      }
      break;
    default:
      break;
  }
  return state;
}

// On-screen table layout:
//   2
//  1 3
//   0

function seat(position) {
  return (state = {}, action) => {
    switch (action.type) {
      case WS_MSG:
        let msg = action.msg;
        switch (msg.type) {
          case "table_view_sit":
            const seats = (msg.table_view && msg.table_view.seats) || [];
            const seatIndex = (position + msg.seat) % 4;
            const seatData = seats[seatIndex];
            return {
              ...state,
              my_num: seatIndex,
              name: (seatData && seatData.name) || "",
              isOpen: seatData ? seatData.isOpen : true,
            };
          default:
            break;
        }
        break;
      default:
        break;
    }
    return state;
  };
}

const tarabishApp = combineReducers({
  screen,
  auth,
  lobby,
  table,
  south: seat(0),
  west: seat(1),
  north: seat(2),
  east: seat(3),
});

export default tarabishApp;
