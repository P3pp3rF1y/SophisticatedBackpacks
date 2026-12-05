package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.Tag;
import net.minecraft.world.entity.player.Player;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeContainerBase;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeContainerType;

public class SleepingUpgradeContainer extends UpgradeContainerBase<SleepingUpgradeWrapper, SleepingUpgradeContainer> {
	public SleepingUpgradeContainer(Player player, int id, SleepingUpgradeWrapper wrapper,
			UpgradeContainerType<SleepingUpgradeWrapper, SleepingUpgradeContainer> type) {
		super(player, id, wrapper, type);
	}

	@Override
	public void handleMessage(CompoundTag data) {
		if (data.contains("keyInteraction")) {
			if (data.contains("keyInteraction", Tag.TAG_BYTE)) {
				byte enabled = data.getByte("keyInteraction");
				if (enabled == 0 || enabled == 1) {
					upgradeWrapper.setKeyInteractionEnabled(enabled == 1);
				}
			}
		} else if (data.contains("action", Tag.TAG_BYTE) && data.getByte("action") == 1) {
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
