import QtQuick
import QtQuick.Controls
import QtQuick.Layouts
import qs.theme

Item {
    id: root

    property string action: ""
    property real fontScale: 1.0

    signal confirmed(string action)
    signal cancelled

    visible: action !== ""

    function message() {
        switch (action) {
        case "logout":
            return "Are you sure you want to log out?";
        case "reboot":
            return "Are you sure you want to reboot?";
        case "poweroff":
            return "Are you sure you want to power off?";
        default:
            return "Are you sure?";
        }
    }

    function actionLabel() {
        switch (action) {
        case "logout":
            return "Log out";
        case "reboot":
            return "Reboot";
        case "poweroff":
            return "Power off";
        default:
            return "Confirm";
        }
    }

    onVisibleChanged: {
        if (visible)
            confirmButton.forceActiveFocus();
    }

    Rectangle {
        anchors.fill: parent
        color: "#99000000"

        MouseArea {
            anchors.fill: parent
            onClicked: root.cancelled()
        }
    }

    Rectangle {
        id: dialog

        width: Theme.scaledSize(390, root.fontScale)
        height: content.implicitHeight + Theme.scaledSize(40, root.fontScale)
        anchors.centerIn: parent
        radius: Theme.scaledSize(14, root.fontScale)
        color: Theme.surfaceContainer
        border.color: Theme.surfaceContainerHighest
        border.width: Theme.scaledSize(1, root.fontScale)

        MouseArea {
            anchors.fill: parent
        }

        ColumnLayout {
            id: content

            anchors.fill: parent
            anchors.margins: Theme.scaledSize(20, root.fontScale)
            spacing: Theme.scaledSize(18, root.fontScale)

            Text {
                Layout.fillWidth: true
                text: "Confirm action"
                font.pixelSize: Theme.scaledFont(Theme.fontLabelLarge, root.fontScale)
                font.bold: true
                color: Theme.surfaceText
                horizontalAlignment: Text.AlignHCenter
            }

            Text {
                Layout.fillWidth: true
                text: root.message()
                font.pixelSize: Theme.scaledFont(Theme.fontLabelMedium, root.fontScale)
                color: Theme.surfaceVariantText
                wrapMode: Text.Wrap
                horizontalAlignment: Text.AlignHCenter
            }

            RowLayout {
                Layout.fillWidth: true
                spacing: Theme.scaledSize(10, root.fontScale)

                Button {
                    id: confirmButton

                    Layout.fillWidth: true
                    Layout.preferredHeight: Theme.scaledSize(40, root.fontScale)
                    text: root.actionLabel()
                    focusPolicy: Qt.StrongFocus
                    KeyNavigation.left: cancelButton
                    KeyNavigation.right: cancelButton
                    onClicked: root.confirmed(root.action)
                    Keys.onPressed: (event) => {
                        if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter || event.key === Qt.Key_Space) {
                            root.confirmed(root.action);
                            event.accepted = true;
                        } else if (event.key === Qt.Key_Escape) {
                            root.cancelled();
                            event.accepted = true;
                        }
                    }

                    background: Rectangle {
                        radius: Theme.scaledSize(7, root.fontScale)
                        color: confirmButton.hovered || confirmButton.activeFocus ? "#eba0ac" : Theme.error
                        border.color: confirmButton.activeFocus ? Theme.surfaceText : "transparent"
                        border.width: Theme.scaledSize(1, root.fontScale)
                    }

                    contentItem: Text {
                        text: confirmButton.text
                        font.pixelSize: Theme.scaledFont(Theme.fontLabelMedium, root.fontScale)
                        font.bold: true
                        color: Theme.primaryText
                        horizontalAlignment: Text.AlignHCenter
                        verticalAlignment: Text.AlignVCenter
                    }
                }

                Button {
                    id: cancelButton

                    Layout.fillWidth: true
                    Layout.preferredHeight: Theme.scaledSize(40, root.fontScale)
                    text: "Cancel"
                    focusPolicy: Qt.StrongFocus
                    KeyNavigation.left: confirmButton
                    KeyNavigation.right: confirmButton
                    onClicked: root.cancelled()
                    Keys.onPressed: (event) => {
                        if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter || event.key === Qt.Key_Space) {
                            root.cancelled();
                            event.accepted = true;
                        } else if (event.key === Qt.Key_Escape) {
                            root.cancelled();
                            event.accepted = true;
                        }
                    }

                    background: Rectangle {
                        radius: Theme.scaledSize(7, root.fontScale)
                        color: cancelButton.hovered || cancelButton.activeFocus ? Theme.surfaceContainerHighest : Theme.surfaceContainerHigh
                        border.color: cancelButton.activeFocus ? Theme.primary : "transparent"
                        border.width: Theme.scaledSize(1, root.fontScale)
                    }

                    contentItem: Text {
                        text: cancelButton.text
                        font.pixelSize: Theme.scaledFont(Theme.fontLabelMedium, root.fontScale)
                        color: Theme.surfaceText
                        horizontalAlignment: Text.AlignHCenter
                        verticalAlignment: Text.AlignVCenter
                    }
                }
            }
        }
    }
}
