package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.nbt.ByteTag;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.world.entity.player.Player;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeContainerBase;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeContainerType;

public class SleepingUpgradeContainer extends UpgradeContainerBase<SleepingUpgradeWrapper, SleepingUpgradeContainer> {
	public SleepingUpgradeContainer(Player player, int id, SleepingUpgradeWrapper wrapper,
			UpgradeContainerType<SleepingUpgradeWrapper, SleepingUpgradeContainer> type) {
		super(player, id, wrapper, type);
	}

	@Override
	public void handlePacket(CompoundTag data) {
		if (data.contains("keyInteraction")) {
			if (data.get("keyInteraction") instanceof ByteTag value) {
				byte enabled = value.value();
				if (enabled == 0 || enabled == 1) {
					upgradeWrapper.setKeyInteractionEnabled(enabled == 1);
				}
			}
		} else if (data.get("action") instanceof ByteTag action && action.value() == 1) {
			SleepingBagService.handleGuiAction(player, upgradeWrapper);
		}
	}

	public void performAction() {
		sendBooleanToServer("action", true);
	}

	public void toggleKeyInteraction() {
		sendBooleanToServer("keyInteraction", !upgradeWrapper.isKeyInteractionEnabled());
	}
}
